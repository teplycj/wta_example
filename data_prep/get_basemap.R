#' Download Census roads and water for map backgrounds
#'
#' @param output_file GeoPackage to create, with layers `roads` and `water`.
#' @param year TIGER/Line year.
#' @param state State abbreviation.
#' @param county County name.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_basemap <- function(
  output_file,
  year = 2024L,
  state = "WA",
  county = "Whatcom",
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  roads <- tigris::roads(state, county, year = year, progress_bar = FALSE)
  water <- tigris::area_water(state, county, year = year, progress_bar = FALSE)
  # Primary, secondary and local roads; not ramps, trails or private drives.
  roads <- roads[roads$MTFCC %in% c("S1100", "S1200", "S1400"), ]

  sf::st_write(
    roads,
    output_file,
    layer = "roads",
    delete_dsn = file.exists(output_file),
    quiet = TRUE
  )
  sf::st_write(water, output_file, layer = "water", quiet = TRUE)
  invisible(output_file)
}
