#' Measure college students per household from ACS person records
#'
#' Reads the ACS Public Use Microdata Sample (PUMS). For each household type,
#' it counts households and college students by age and by whether they live
#' with a parent or grandparent. Requires a Census API key.
#'
#' @param output_file CSV to create. The `student_housing` row covers students
#'   in group quarters, so it has no households.
#' @param areas PUMA codes that together cover the study area.
#' @param year Last year of the 5-year ACS period.
#' @param state Two-digit state FIPS code.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_student_rates <- function(
  output_file,
  areas = c("27301", "27302"),
  year = 2024L,
  state = "53",
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  people <- get_pums_people(areas, year, state)

  # RELSHIPP: 20 is the householder, 25 to 27 are children, 30 is a grandchild,
  # and 37 and 38 are group quarters. TEN: 1 and 2 are owned, 3 and 4 rented.
  householders <- people[people$RELSHIPP == 20, ]
  rows <- match(people$SERIALNO, householders$SERIALNO)
  age_group <- cut(
    householders$AGEP[rows],
    c(0, 24, 34, 44, 54, 64, Inf),
    c("15_24", "25_34", "35_44", "45_54", "55_64", "65_up")
  )
  people$type <- paste(
    ifelse(householders$TEN[rows] %in% 3:4, "rent", "own"),
    age_group,
    sep = "_"
  )
  people$type[people$RELSHIPP %in% 37:38] <- "student_housing"

  # SCHG: 15 is undergraduate and 16 is graduate or professional school.
  students <- people[people$SCHG %in% 15:16, ]
  students$group <- paste0(
    ifelse(students$RELSHIPP %in% c(25:27, 30), "parents", "other"),
    ifelse(students$AGEP < 25, "_under_25", "_25_up")
  )
  counts <- stats::xtabs(PWGTP ~ type + group, students)
  households <- stats::xtabs(PWGTP ~ type, people[people$RELSHIPP == 20, ])

  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(
    data.frame(
      type = rownames(counts),
      households = as.numeric(households[rownames(counts)]),
      as.data.frame.matrix(counts),
      records = as.numeric(table(students$type)[rownames(counts)]),
      row.names = NULL
    ),
    output_file
  )
  invisible(output_file)
}

#' Read ACS person records
#' @inheritParams download_student_rates
#' @return A data frame with one row per person in the sample.
get_pums_people <- function(areas, year, state) {
  columns <- c("AGEP", "SCHG", "RELSHIPP", "TEN", "PWGTP")
  records <- httr2::request("https://api.census.gov/data") |>
    httr2::req_url_path_append(year, "acs/acs5/pums") |>
    httr2::req_url_query(
      get = paste(c("SERIALNO", columns), collapse = ","),
      `for` = paste0(
        "public use microdata area:",
        paste(areas, collapse = ",")
      ),
      `in` = paste0("state:", state),
      key = Sys.getenv("CENSUS_API_KEY")
    ) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 4, retry_on_failure = TRUE) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE)
  people <- as.data.frame(records[-1, ])
  names(people) <- records[1, ]
  people[columns] <- lapply(people[columns], as.numeric)
  people
}
