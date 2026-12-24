#' Download households by tenure and age of householder for block groups
#'
#' Uses the 2020 Census table H13. It is a full count, but the Census Bureau
#' adds small random changes to protect privacy. Requires a Census API key.
#'
#' @param output_file CSV to create, with `geoid` and one column per household
#'   type, such as `rent_15_24` or `own_65_up`.
#' @param state,county Two-digit state and three-digit county FIPS codes.
#' @param overwrite Replace an existing file?
#' @return `output_file`, invisibly.
download_households <- function(
  output_file,
  state = "53",
  county = "073",
  overwrite = FALSE
) {
  if (file.exists(output_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {output_file}}.")
    return(invisible(output_file))
  }
  # H13 has nine age groups for owners (003 to 011) and renters (013 to 021).
  ages <- c(
    "15_24",
    "25_34",
    "35_44",
    "45_54",
    rep("55_64", 2),
    rep("65_up", 3)
  )
  types <- c(paste0("own_", ages), paste0("rent_", ages))
  names(types) <- sprintf("H13_%03dN", c(3:11, 13:21))

  counts <- tidycensus::get_decennial(
    geography = "block group",
    variables = names(types),
    year = 2020,
    sumfile = "dhc",
    state = state,
    county = county
  )
  households <- tapply(
    counts$value,
    list(counts$GEOID, factor(types[counts$variable], unique(types))),
    sum
  )
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(
    data.frame(geoid = rownames(households), households, row.names = NULL),
    output_file
  )
  invisible(output_file)
}
