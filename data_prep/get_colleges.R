#' Download college locations and fall headcounts
#'
#' Reads federal IPEDS data through the Urban Institute Education Data API.
#' Headcounts include part-time and online students.
#'
#' @param unit_ids Named vector of IPEDS unit IDs. Names become college names.
#' @param years Fall terms to average.
#' @param output_file CSV to create.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_colleges <- function(
  unit_ids,
  years,
  output_file,
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  ids <- paste(unit_ids, collapse = ",")
  headcount <- purrr::map(years, \(year) {
    get_ipeds(
      paste0("fall-enrollment/", year, "/99/race/sex/"),
      unitid = ids,
      sex = 99,
      race = 99,
      ftpt = 99
    )[c("unitid", "year", "enrollment_fall")]
  }) |>
    dplyr::bind_rows()
  if (nrow(headcount) != length(unit_ids) * length(years)) {
    cli::cli_abort("Expected one headcount for each college and year.")
  }
  places <- get_ipeds(paste0("directory/", max(years), "/"), unitid = ids)
  rows <- match(unit_ids, places$unitid)

  colleges <- data.frame(
    college = names(unit_ids),
    unit_id = unname(unit_ids),
    name = places$inst_name[rows],
    latitude = places$latitude[rows],
    longitude = places$longitude[rows],
    first_year = min(years),
    last_year = max(years),
    mean_headcount = as.numeric(
      tapply(headcount$enrollment_fall, headcount$unitid, mean)[
        as.character(unit_ids)
      ]
    )
  )
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(colleges, output_file)
  invisible(output_file)
}

#' Download fall headcounts by age group
#'
#' Colleges must report age only in odd years. Students under 18 are left out,
#' because most are high school students who take college classes.
#'
#' @param unit_ids Named vector of IPEDS unit IDs. Names become college names.
#' @param years Fall terms to average. Use odd years.
#' @param output_file CSV to create.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_college_ages <- function(
  unit_ids,
  years,
  output_file,
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  counts <- purrr::map(years, \(year) {
    get_ipeds(
      paste0("fall-enrollment/", year, "/99/age/sex/"),
      unitid = paste(unit_ids, collapse = ","),
      sex = 99,
      ftpt = 99
    )[c("unitid", "year", "age", "enrollment_fall")]
  }) |>
    dplyr::bind_rows()
  if (nrow(unique(counts[1:2])) != length(unit_ids) * length(years)) {
    cli::cli_abort("Expected age counts for each college and year.")
  }
  # Age codes: 21 to 23 are ages 18 to 24, and 24 to 29 are 25 or older.
  yearly_mean <- function(codes) {
    rows <- counts$age %in% codes
    total <- tapply(counts$enrollment_fall[rows], counts$unitid[rows], sum)
    as.numeric(total[as.character(unit_ids)]) / length(years)
  }
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(
    data.frame(
      college = names(unit_ids),
      under_25 = yearly_mean(21:23),
      age_25_up = yearly_mean(24:29)
    ),
    output_file
  )
  invisible(output_file)
}

#' Read one IPEDS table
#' @param path Path after `ipeds/`.
#' @param ... Query filters.
#' @return A data frame.
get_ipeds <- function(path, ...) {
  httr2::request(
    "https://educationdata.urban.org/api/v1/college-university/ipeds"
  ) |>
    httr2::req_url_path_append(path) |>
    httr2::req_url_query(...) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 4, retry_on_failure = TRUE) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE) |>
    purrr::pluck("results")
}
