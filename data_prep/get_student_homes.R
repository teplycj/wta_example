#' Get college student counts by home area
#'
#' Downloads American Community Survey (ACS) 5-year table B14007 with area
#' boundaries. Counts include students at all colleges, not only WWU.
#' Requires a Census API key in the `CENSUS_API_KEY` environment variable.
#'
#' @param geography Census geography, e.g. `"block group"` or `"tract"`.
#' @param year Last year of the 5-year ACS period.
#' @param state State abbreviation.
#' @param county County name.
#' @return An `sf` object with one row per area. Columns ending in `_moe` are
#'   90 percent margins of error.
get_student_homes <- function(
  geography = "block group",
  year = 2024,
  state = "WA",
  county = "Whatcom"
) {
  if (!nzchar(Sys.getenv("CENSUS_API_KEY"))) {
    cli::cli_abort(c(
      "No Census API key found.",
      "i" = "Set {.envvar CENSUS_API_KEY} in {.file ~/.Renviron}.",
      "i" = "Then restart R."
    ))
  }

  areas <- tidycensus::get_acs(
    geography = geography,
    variables = c(
      population_3plus = "B14007_001",
      undergraduate = "B14007_017",
      graduate = "B14007_018"
    ),
    year = year,
    survey = "acs5",
    state = state,
    county = county,
    output = "wide",
    geometry = TRUE,
    progress_bar = FALSE
  )

  areas <- areas |>
    dplyr::rename_with(
      \(x) sub("E$", "", x),
      dplyr::matches("^(population_3plus|undergraduate|graduate)E$")
    ) |>
    dplyr::rename_with(
      \(x) sub("M$", "_moe", x),
      dplyr::matches("^(population_3plus|undergraduate|graduate)M$")
    )

  areas$acs_year <- year
  areas$students <- areas$undergraduate + areas$graduate
  # Census guidance: when several estimates are zero, count only the largest of
  # their margins of error.
  areas$students_moe <- ifelse(
    areas$students == 0,
    pmax(areas$undergraduate_moe, areas$graduate_moe),
    sqrt(areas$undergraduate_moe^2 + areas$graduate_moe^2)
  )

  areas |>
    dplyr::select(
      geoid = "GEOID",
      name = "NAME",
      "acs_year",
      dplyr::starts_with("population_3plus"),
      dplyr::starts_with("undergraduate"),
      dplyr::starts_with("graduate"),
      dplyr::starts_with("students")
    )
}

#' Save college student counts for block groups and tracts
#'
#' Writes one GeoPackage per geography. Existing files are kept unless
#' `overwrite` is `TRUE`.
#'
#' @param output_dir Folder for the output files. Created if missing.
#' @param year Last year of the 5-year ACS period.
#' @param overwrite Replace existing files?
#' @return The output file paths, invisibly.
download_student_homes <- function(output_dir, year = 2024, overwrite = FALSE) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  geographies <- c("block group", "tract")
  files <- file.path(
    output_dir,
    paste0("student_homes_", sub(" ", "_", geographies), "_", year, ".gpkg")
  )

  purrr::walk2(geographies, files, \(geography, file) {
    if (file.exists(file) && !overwrite) {
      cli::cli_inform("Keeping existing file {.file {file}}.")
      return(invisible(NULL))
    }
    get_student_homes(geography = geography, year = year) |>
      sf::st_write(dsn = file, delete_dsn = file.exists(file), quiet = TRUE)
  })
  invisible(files)
}
