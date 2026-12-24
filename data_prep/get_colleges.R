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
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE) |>
    purrr::pluck("results")
}
