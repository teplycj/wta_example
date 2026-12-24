#' Download counts of young renter households for block groups
#'
#' Uses the 2020 Census table H13 (tenure by age of householder). It is a full
#' count, but the Census Bureau adds small random changes to protect privacy.
#' Requires a Census API key.
#'
#' @param output_file CSV to create, with `geoid`, `young_renters` (renter
#'   households with a householder aged 15 to 24) and `other_households`.
#' @param state,county Two-digit state and three-digit county FIPS codes.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_young_renters <- function(
  output_file,
  state = "53",
  county = "073",
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  households <- tidycensus::get_decennial(
    geography = "block group",
    variables = c(all = "H13_001N", young_renters = "H13_013N"),
    year = 2020,
    sumfile = "dhc",
    state = state,
    county = county,
    output = "wide"
  )
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(
    data.frame(
      geoid = households$GEOID,
      young_renters = households$young_renters,
      other_households = households$all - households$young_renters
    ),
    output_file
  )
  invisible(output_file)
}
