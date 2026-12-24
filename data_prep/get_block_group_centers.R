#' Download population centers and student housing for block groups
#'
#' Combines the 2020 Census centers of population with the number of people in
#' college student housing (table P18). Requires a Census API key.
#'
#' @param output_file CSV to create.
#' @param state,county Two-digit state and three-digit county FIPS codes.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_block_group_centers <- function(
  output_file,
  state = "53",
  county = "073",
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  centers <- data.table::fread(
    paste0(
      "https://www2.census.gov/geo/docs/reference/cenpop2020/blkgrp/",
      "CenPop2020_Mean_BG",
      state,
      ".txt"
    ),
    colClasses = list(
      character = c("STATEFP", "COUNTYFP", "TRACTCE", "BLKGRPCE")
    ),
    data.table = FALSE
  )
  centers <- centers[centers$COUNTYFP == county, ]
  centers$geoid <- paste0(
    centers$STATEFP,
    centers$COUNTYFP,
    centers$TRACTCE,
    centers$BLKGRPCE
  )

  # Students in college housing: male and female, in three age groups each.
  housing <- tidycensus::get_decennial(
    geography = "block group",
    variables = paste0(
      "P18_",
      c("010", "020", "030", "041", "051", "061"),
      "N"
    ),
    year = 2020,
    sumfile = "dhc",
    state = state,
    county = county
  )
  in_housing <- tapply(housing$value, housing$GEOID, sum)
  if (!setequal(names(in_housing), centers$geoid)) {
    cli::cli_abort("Population centers and housing cover different areas.")
  }

  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(
    data.frame(
      geoid = centers$geoid,
      latitude = as.numeric(centers$LATITUDE),
      longitude = as.numeric(centers$LONGITUDE),
      population_2020 = centers$POPULATION,
      student_housing_2020 = as.numeric(in_housing[centers$geoid])
    ),
    output_file
  )
  invisible(output_file)
}
