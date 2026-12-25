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
#' scales a prediction from housing data to the ACS counts, then averages
#' the two (a Fay-Herriot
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

#' Measure the road distance from each area to each college
#'
#' Finds the shortest route on the Census road network. Homes and colleges join
#' the network at the nearest road, in a straight line. The network has no
#' ferries and stops at the Canadian border, so distances from Lummi Island and
#' Point Roberts are approximate.
#'
#' @param homes,centers,colleges,roads See `estimate_wwu_students()`.
#' @return Matrix of distances in km, with one row per area and one named column
#'   per college.
measure_college_distance <- function(homes, centers, colleges, roads) {
  rows <- match(homes$geoid, centers$geoid)
  stopifnot(!anyNA(rows))
  network <- build_road_network(roads)

  join_network <- function(places) {
    points <- places |>
      sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
      sf::st_transform(sf::st_crs(network$nodes))
    node <- sf::st_nearest_feature(points, network$nodes)
    gap_m <- sf::st_distance(
      points,
      network$nodes[node, ],
      by_element = TRUE
    )
    list(name = network$nodes$name[node], gap_m = as.numeric(gap_m))
  }
  from <- join_network(centers[rows, ])
  to <- join_network(colleges)

  # Several areas can join at the same node, so look up each node only once.
  route_m <- igraph::distances(
    network$graph,
    v = unique(from$name),
    to = to$name
  )[match(from$name, unique(from$name)), ]
  distance_km <- (route_m + outer(from$gap_m, to$gap_m, `+`)) / 1000
  dimnames(distance_km) <- list(NULL, colleges$college)
  distance_km
}

#' Turn road lines into a network
#'
#' Census roads share a point wherever they meet, so each point becomes a node.
#' Only the largest connected part is kept.
#'
#' @param roads `sf` lines from the `roads` layer of `download_basemap()`.
#' @return A list: `graph`, an igraph object with lengths in meters as weights,
#'   and `nodes`, an `sf` object of its points.
build_road_network <- function(roads) {
  points <- sf::st_geometry(roads) |>
    sf::st_transform(32610) |>
    sf::st_cast("MULTILINESTRING") |>
    sf::st_cast("LINESTRING") |>
    sf::st_coordinates()
  # Round to 0.1 m so that shared points match.
  points[, 1:2] <- round(points[, 1:2], 1)
  start <- points[-nrow(points), ]
  end <- points[-1, ]
  length_m <- sqrt(rowSums((end[, 1:2] - start[, 1:2])^2))
  keep <- start[, "L1"] == end[, "L1"] & length_m > 0

  node_name <- function(x) paste(x[, 1], x[, 2])
  graph <- data.frame(
    from = node_name(start),
    to = node_name(end),
    weight = length_m
  )[keep, ] |>
    igraph::graph_from_data_frame(directed = FALSE) |>
    igraph::largest_component()

  name <- igraph::V(graph)$name
  xy <- points[match(name, node_name(points)), 1:2]
  nodes <- data.frame(name = name, x = xy[, 1], y = xy[, 2]) |>
    sf::st_as_sf(coords = c("x", "y"), crs = 32610)
  list(graph = graph, nodes = nodes)
}

#' Estimate students in each area by age and home type
#'
#' Applies the county rate of students per household to the households in each
#' area, blends the result with the ACS count, and scales students under 25 to
#' the number that the colleges report. The ACS missed many young students in
#' 2020, when campuses closed.
#'
#' @param homes Data frame with `geoid`, `students` and `students_moe`.
#' @param households Data frame from `download_households()`.
#' @param student_housing People in student housing in each area.
#' @param rates Data frame from `download_student_rates()`.
#' @param under_25 Students under 25 at all colleges together.
#' @return A matrix with one row per area and five columns: `housing`,
#'   `other_under_25`, `parents_under_25`, `other_25_up`, `parents_25_up`.
estimate_student_groups <- function(
  homes,
  households,
  student_housing,
  rates,
  under_25
) {
  groups <- c(
    "other_under_25",
    "parents_under_25",
    "other_25_up",
    "parents_25_up"
  )
  in_homes <- rates[rates$type != "student_housing", ]
  in_housing <- rates[rates$type == "student_housing", groups]
  rows <- match(homes$geoid, households$geoid)
  stopifnot(!anyNA(rows), all(in_homes$type %in% names(households)))

  per_household <- as.matrix(in_homes[groups] / in_homes$households)
  predicted <- cbind(
    housing = student_housing * sum(in_housing) / sum(student_housing),
    as.matrix(households[rows, in_homes$type]) %*% per_household
  )
  corrected <- correct_students(
    students = homes$students,
    moe = homes$students_moe,
    predictors = cbind(predicted = rowSums(predicted))
  )
  estimate <- predicted / rowSums(predicted) * corrected$students

  # Nearly all students in student housing are under 25.
  young <- c("housing", "other_under_25", "parents_under_25")
  estimate[, young] <- estimate[, young] * under_25 / sum(estimate[, young])
  rownames(estimate) <- homes$geoid
  estimate
}

#' Weight a college by its distance from home
#'
#' With the exponential form, each extra km has the same effect at any distance.
#' With the power form, each extra km matters less when the trip is long.
#'
#' @param distance_km Distances in km.
#' @param decay Effect per km (exponential) or exponent (power).
#' @param form `"exponential"` or `"power"`.
#' @return Weights with the same shape as `distance_km`.
weight_distance <- function(
  distance_km,
  decay,
  form = c("exponential", "power")
) {
  switch(
    match.arg(form),
    exponential = exp(-decay * distance_km),
    # The power form has no limit near zero, so use at least 0.5 km.
    power = pmax(distance_km, 0.5)^-decay
  )
}

#' Assign students to colleges by age and home type
#'
#' Students in student housing go to the nearest college. The other students of
#' each college are split between homes with and without parents, and then
#' spread over the areas with a doubly constrained gravity model.
#'
#' @param groups Matrix from `estimate_student_groups()`.
#' @param distance_km Matrix from `measure_college_distance()`.
#' @param ages Data frame from `download_college_ages()`, in the column order of
#'   `distance_km`.
#' @param decay,form See `weight_distance()`.
#' @param parent_odds How many times higher the odds of living with parents are
#'   for two-year college students than for WWU students.
#' @return A list of two matrices, `housing` and `total`, with estimated
#'   students by area and college. Students aged 25 or older who do not fit in a
#'   local college are left out: they probably study online or elsewhere.
assign_colleges <- function(
  groups,
  distance_km,
  ages,
  decay,
  form = "exponential",
  parent_odds = 1
) {
  stopifnot(
    identical(ages$college, colnames(distance_km)),
    nrow(groups) == nrow(distance_km)
  )
  local <- weight_distance(distance_km, decay, form)
  odds <- ifelse(ages$college == "wwu", 1, parent_odds)

  housing <- distance_km * 0
  nearest <- max.col(-distance_km, ties.method = "first")
  housing[cbind(seq_along(nearest), nearest)] <- groups[, "housing"]

  spread <- function(home_types, college_totals, weights, odds) {
    students <- groups[, home_types]
    # First split each college between the two home types, then map each type.
    by_type <- balance_table(
      weights = rbind(rep(1, length(odds)), odds),
      row_totals = colSums(students),
      column_totals = college_totals
    )
    balance_table(weights, students[, 1], by_type[1, ]) +
      balance_table(weights, students[, 2], by_type[2, ])
  }

  young <- spread(
    c("other_under_25", "parents_under_25"),
    college_totals = ages$under_25 - colSums(housing),
    weights = local,
    odds = odds
  )
  # A fifth "college" takes the older students who study online or elsewhere.
  # Its average weight means that it takes a similar share of every area.
  older_types <- c("other_25_up", "parents_25_up")
  elsewhere <- sum(groups[, older_types]) - sum(ages$age_25_up)
  older <- spread(
    older_types,
    college_totals = c(ages$age_25_up, elsewhere),
    weights = cbind(local, elsewhere = rowMeans(local)),
    odds = c(odds, 1)
  )
  list(
    housing = housing,
    total = housing + young + older[, colnames(distance_km)]
  )
}

#' Estimate WWU students by area under several sets of assumptions
#'
#' @param homes `sf` object of block groups from `get_student_homes()`.
#' @param centers Data frame from `download_block_group_centers()`.
#' @param households Data frame from `download_households()`.
#' @param rates Data frame from `download_student_rates()`.
#' @param colleges Data frame from `download_colleges()`.
#' @param ages Data frame from `download_college_ages()`.
#' @param roads `sf` lines from the `roads` layer of `download_basemap()`.
#' @param scenarios Data frame with `scenario`, `decay`, `form` and
#'   `parent_odds`. Must include `medium`, which is the main estimate.
#' @return A list. `areas` is `homes` with student groups, road distance to
#'   WWU, and estimated WWU students. In it, `wwu_low` and `wwu_high` are the
#'   range across `scenarios`; they do not include survey error.
#'   `wwu_uncorrected` uses only the ACS counts and college sizes, scaled to the
#'   same WWU total. `by_college` has one row per area, college and scenario.
#'   Its extra `raw` scenario splits the ACS count by college size.
estimate_wwu_students <- function(
  homes,
  centers,
  households,
  rates,
  colleges,
  ages,
  roads,
  scenarios
) {
  rows <- match(homes$geoid, centers$geoid)
  stopifnot(
    !anyNA(rows),
    "medium" %in% scenarios$scenario,
    identical(ages$college, colleges$college)
  )
  student_housing <- centers$student_housing_2020[rows]
  distance_km <- measure_college_distance(homes, centers, colleges, roads)
  groups <- estimate_student_groups(
    homes,
    households,
    student_housing,
    rates,
    under_25 = sum(ages$under_25)
  )
  results <- purrr::pmap(
    scenarios[c("decay", "form", "parent_odds")],
    \(decay, form, parent_odds) {
      assign_colleges(groups, distance_km, ages, decay, form, parent_odds)
    }
  ) |>
    stats::setNames(scenarios$scenario)
  wwu <- purrr::map(results, \(x) x$total[, "wwu"]) |> do.call(what = cbind)

  uncorrected <- allocate_students(
    students = homes$students,
    student_housing = student_housing,
    distance_km = distance_km,
    headcount = colleges$mean_headcount,
    decay = scenarios$decay[scenarios$scenario == "medium"]
  )$total[, "wwu"]

  homes$young_renters <- households$rent_15_24[
    match(homes$geoid, households$geoid)
  ]
  homes$student_housing_2020 <- student_housing
  homes$students_corrected <- rowSums(groups)
  homes$km_to_wwu <- distance_km[, "wwu"]
  homes$wwu_uncorrected <- uncorrected * sum(wwu[, "medium"]) / sum(uncorrected)
  homes$wwu_housing <- results$medium$housing[, "wwu"]
  homes$wwu_students <- wwu[, "medium"]
  homes$wwu_commuters <- homes$wwu_students - homes$wwu_housing
  homes$wwu_low <- apply(wwu, 1, min)
  homes$wwu_high <- apply(wwu, 1, max)

  # The medium result is already in `wwu_students`.
  others <- wwu[, colnames(wwu) != "medium", drop = FALSE]
  colnames(others) <- paste0("wwu_students_", colnames(others))

  raw <- outer(homes$students, colleges$mean_headcount) /
    sum(colleges$mean_headcount)
  by_college <- c(list(raw = raw), purrr::map(results, "total")) |>
    purrr::imap(\(x, scenario) {
      data.frame(
        geoid = rep(homes$geoid, times = ncol(distance_km)),
        college = rep(colleges$college, each = nrow(homes)),
        method = scenario,
        km = as.vector(distance_km),
        students = as.vector(x)
      )
    }) |>
    purrr::list_rbind()

  list(
    areas = dplyr::bind_cols(homes, as.data.frame(others)),
    by_college = by_college
  )
}

#' Add up block group estimates to tracts
#'
#' @param block_groups `areas` from `estimate_wwu_students()`.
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
  by_scenario <- sums[grep("^wwu_students", names(sums))]
  data.frame(
    geoid = rownames(sums),
    name = tracts$name[rows],
    sums,
    students_moe = tracts$students_moe[rows],
    wwu_low = do.call(pmin, by_scenario),
    wwu_high = do.call(pmax, by_scenario),
    row.names = NULL
  )
}
