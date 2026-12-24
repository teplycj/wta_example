#' Balance a table to fixed row and column totals
#'
#' Iterative proportional fitting: scales rows and columns in turn until both
#' sets of totals match.
#'
#' @param weights Matrix of positive starting weights.
#' @param row_totals,column_totals Target totals, with equal sums.
#' @param tolerance Largest allowed difference from a target.
#' @param max_steps Most rounds of scaling to try.
#' @return A matrix with the same shape as `weights`.
balance_table <- function(
  weights,
  row_totals,
  column_totals,
  tolerance = 1e-6,
  max_steps = 5000L
) {
  stopifnot(
    all(weights > 0),
    all(row_totals >= 0),
    all(column_totals >= 0),
    abs(sum(row_totals) - sum(column_totals)) < tolerance
  )
  for (step in seq_len(max_steps)) {
    weights <- weights * (row_totals / rowSums(weights))
    weights[row_totals == 0, ] <- 0
    if (max(abs(colSums(weights) - column_totals)) < tolerance) {
      return(weights)
    }
    weights <- sweep(weights, 2, column_totals / colSums(weights), `*`)
  }
  cli::cli_abort("The table did not balance after {max_steps} steps.")
}

#' Estimate which college the students in each area attend
#'
#' A doubly constrained gravity model. Each area keeps its student count,
#' and each college gets its share of the total. Residents of student housing
#' are assigned to the nearest college first.
#'
#' @param students Students in each area.
#' @param student_housing People in student housing in each area.
#' @param distance_km Matrix of distances, with one row per area and one named
#'   column per college.
#' @param headcount College headcounts, in the column order of `distance_km`.
#' @param decay Distance effect per km. Larger values keep students closer to
#'   their college.
#' @return A list of two matrices, `housing` and `total`, with estimated
#'   students by area and college.
allocate_students <- function(
  students,
  student_housing,
  distance_km,
  headcount,
  decay
) {
  stopifnot(
    length(students) == nrow(distance_km),
    length(student_housing) == nrow(distance_km),
    length(headcount) == ncol(distance_km)
  )
  college_totals <- headcount / sum(headcount) * sum(students)

  # The 2020 Census can count more housing residents than there are students in
  # the later ACS period, so the student count is the limit.
  housed <- pmin(student_housing, students)
  housing <- distance_km * 0
  nearest <- max.col(-distance_km, ties.method = "first")
  housing[cbind(seq_along(housed), nearest)] <- housed

  others <- balance_table(
    weights = exp(-decay * distance_km),
    row_totals = students - housed,
    column_totals = college_totals - colSums(housing)
  )
  list(housing = housing, total = housing + others)
}

#' Correct noisy student counts with housing data
#'
#' ACS counts for small areas have large margins of error. This function
#' predicts students from young renter households, student housing and other
#' households, then averages the prediction with the ACS count (a Fay-Herriot
#' small area model). Smaller areas have larger relative errors, so their ACS
#' counts get less weight.
#'
#' @param students,moe ACS student counts and 90 percent margins of error.
#' @param predictors Numeric matrix with one row per area and no intercept.
#' @param tolerance Largest allowed change between steps.
#' @param max_steps Most steps to try.
#' @return A list: `students` (corrected, same sum as the ACS counts),
#'   `predicted`, `acs_weight` (0 to 1) and `coefficients`.
correct_students <- function(
  students,
  moe,
  predictors,
  tolerance = 1e-4,
  max_steps = 200L
) {
  stopifnot(
    length(students) == nrow(predictors),
    length(moe) == length(students),
    !anyNA(predictors)
  )
  # A count that is low by chance also reports a margin that is too small. Use
  # the usual variance for an area of the expected size, not its own margin.
  counted <- students > 0
  curve <- stats::glm(
    acs_variance ~ log_students,
    family = stats::quasi(link = "log", variance = "mu^2"),
    data = data.frame(
      acs_variance = (moe[counted] / 1.645)^2,
      log_students = log(students[counted])
    )
  )
  survey_variance <- function(expected) {
    # Below 5 students the curve has no data.
    new_data <- data.frame(log_students = log(pmax(expected, 5)))
    unname(stats::predict(curve, new_data, type = "response"))
  }
  predicted <- rep(mean(students), length(students))

  for (step in seq_len(max_steps)) {
    error <- survey_variance(predicted)
    # Prediction error grows with size. Choose the size of that error so that
    # the misses are as large as the two errors together imply.
    excess <- function(cv) {
      sum((students - predicted)^2 / (error + (cv * predicted)^2)) -
        (length(students) - ncol(predictors))
    }
    cv <- if (excess(0) <= 0) 0 else stats::uniroot(excess, c(0, 10))$root
    model_error <- (cv * predicted)^2
    fit <- stats::lm.wfit(predictors, students, 1 / (error + model_error))
    if (any(fit$coefficients < 0)) {
      cli::cli_abort("A housing predictor has a negative effect on students.")
    }
    change <- max(abs(fit$fitted.values - predicted))
    predicted <- fit$fitted.values
    if (change < tolerance) {
      acs_weight <- model_error / (model_error + error)
      blend <- acs_weight * students + (1 - acs_weight) * predicted
      return(list(
        students = blend * sum(students) / sum(blend),
        predicted = predicted,
        acs_weight = acs_weight,
        coefficients = fit$coefficients
      ))
    }
  }
  cli::cli_abort("The correction did not settle after {max_steps} steps.")
}

#' Measure the distance from each area to each college
#'
#' @inheritParams estimate_wwu_students
#' @return Matrix of straight-line distances in km, with one row per area and
#'   one named column per college.
measure_college_distance <- function(homes, centers, colleges) {
  rows <- match(homes$geoid, centers$geoid)
  stopifnot(!anyNA(rows))
  to_points <- function(x) {
    sf::st_as_sf(x, coords = c("longitude", "latitude"), crs = 4326)
  }
  distance_m <- sf::st_distance(
    to_points(centers[rows, ]),
    to_points(colleges)
  ) |>
    as.numeric() |>
    matrix(nrow = nrow(homes), dimnames = list(NULL, colleges$college))
  distance_m / 1000
}

#' Estimate WWU students by area for several distance effects
#'
#' @param homes `sf` object of block groups from `get_student_homes()`.
#' @param centers Data frame from `download_block_group_centers()`.
#' @param renters Data frame from `download_young_renters()`.
#' @param colleges Data frame from `download_colleges()`.
#' @param decay Named vector of distance effects. Must include `medium`, which
#'   is the main estimate.
#' @return `homes` with student housing, corrected student counts, distance to
#'   WWU, and estimated WWU students. `wwu_uncorrected` is the main estimate
#'   from the ACS counts without the housing correction. `wwu_low` and
#'   `wwu_high` are the range across `decay`; they do not include survey error.
estimate_wwu_students <- function(
  homes,
  centers,
  renters,
  colleges,
  decay = c(weak = 0.1, medium = 0.2, strong = 0.4)
) {
  rows <- match(homes$geoid, centers$geoid)
  stopifnot(!anyNA(rows), "medium" %in% names(decay))
  homes$student_housing_2020 <- centers$student_housing_2020[rows]

  renter_rows <- match(homes$geoid, renters$geoid)
  stopifnot(!anyNA(renter_rows))
  homes$young_renters <- renters$young_renters[renter_rows]
  corrected <- correct_students(
    students = homes$students,
    moe = homes$students_moe,
    predictors = cbind(
      young_renters = homes$young_renters,
      student_housing = homes$student_housing_2020,
      other_households = renters$other_households[renter_rows]
    )
  )
  homes$students_corrected <- corrected$students
  homes$acs_weight <- corrected$acs_weight

  distance_km <- measure_college_distance(homes, centers, colleges)
  allocate <- function(students, decay) {
    allocate_students(
      students = students,
      student_housing = homes$student_housing_2020,
      distance_km = distance_km,
      headcount = colleges$mean_headcount,
      decay = decay
    )
  }
  results <- purrr::map(decay, \(x) allocate(homes$students_corrected, x))
  uncorrected <- allocate(homes$students, decay[["medium"]])
  wwu <- purrr::map(results, \(x) x$total[, "wwu"]) |> do.call(what = cbind)

  homes$km_to_wwu <- distance_km[, "wwu"]
  homes$wwu_housing <- results$medium$housing[, "wwu"]
  homes$wwu_students <- wwu[, "medium"]
  homes$wwu_uncorrected <- uncorrected$total[, "wwu"]
  homes$wwu_commuters <- homes$wwu_students - homes$wwu_housing
  homes$wwu_low <- apply(wwu, 1, min)
  homes$wwu_high <- apply(wwu, 1, max)

  # The medium result is already in `wwu_students`.
  others <- wwu[, colnames(wwu) != "medium", drop = FALSE]
  colnames(others) <- paste0("wwu_students_", colnames(others))
  dplyr::bind_cols(homes, as.data.frame(others))
}

#' Compare raw counts with the model for every college
#'
#' The Census does not say which college a student attends. The `raw` method
#' therefore splits the count in each area by college size, with no distance
#' effect, no student housing step and no housing correction.
#'
#' @param homes Result of `estimate_wwu_students()`.
#' @param centers,colleges,decay See `estimate_wwu_students()`.
#' @return A data frame with one row per area, college and method: `geoid`,
#'   `college`, `method`, `km` (distance to that college) and `students`.
compare_methods <- function(homes, centers, colleges, decay) {
  distance_km <- measure_college_distance(homes, centers, colleges)
  headcount <- colleges$mean_headcount
  modelled <- purrr::map(decay, \(x) {
    allocate_students(
      students = homes$students_corrected,
      student_housing = homes$student_housing_2020,
      distance_km = distance_km,
      headcount = headcount,
      decay = x
    )$total
  })
  raw <- outer(homes$students, headcount / sum(headcount))

  purrr::imap(c(list(raw = raw), modelled), \(x, method) {
    data.frame(
      geoid = rep(homes$geoid, times = ncol(distance_km)),
      college = rep(colleges$college, each = nrow(homes)),
      method = method,
      km = as.vector(distance_km),
      students = as.vector(x)
    )
  }) |>
    purrr::list_rbind()
}

#' Add up block group estimates to tracts
#'
#' @param block_groups Data frame from `estimate_wwu_students()`.
#' @param tracts Data frame of tracts from `get_student_homes()`, used for the
#'   tract-level margins of error.
#' @return A data frame with one row per tract. The range is calculated again
#'   from the tract totals.
sum_to_tracts <- function(block_groups, tracts) {
  add_columns <- c(
    "students",
    "students_corrected",
    "young_renters",
    "wwu_uncorrected",
    "wwu_housing",
    "wwu_commuters",
    grep("^wwu_students", names(block_groups), value = TRUE)
  )
  sums <- rowsum(
    as.data.frame(block_groups)[add_columns],
    group = substr(block_groups$geoid, 1, 11)
  )
  rows <- match(rownames(sums), tracts$geoid)
  stopifnot(!anyNA(rows), all(sums$students == tracts$students[rows]))
  by_decay <- sums[grep("^wwu_students", names(sums))]
  data.frame(
    geoid = rownames(sums),
    name = tracts$name[rows],
    sums,
    students_moe = tracts$students_moe[rows],
    wwu_low = do.call(pmin, by_decay),
    wwu_high = do.call(pmax, by_decay),
    row.names = NULL
  )
}
