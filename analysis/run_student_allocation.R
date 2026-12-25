# Estimate where WWU students live from Census counts of all college students.
# Run data_prep/prep_data.R first.

source("analysis/student_allocation.R")
source("analysis/plot_student_allocation.R")

# National odds of living with parents, for community college students compared
# with students at public four-year colleges. Percentages are from NPSAS:16, in
# https://files.eric.ed.gov/fulltext/ED606186.pdf. Students living on campus are
# left out.
parent_odds <- (39.4 / 59.1) / (18.8 / 52.3)

# "medium" is the main estimate. The others test one assumption each. There is
# no local data to choose between them. "parents_4x" puts about half of the
# young students who live with parents at the two-year colleges. "medium" puts
# 30% there.
# Decay is per km of road for the exponential form. The power form has the same
# effect as "medium" at about 6 km.
scenarios <- data.frame(
  scenario = c(
    "weak",
    "medium",
    "strong",
    "power",
    "parents_equal",
    "parents_4x"
  ),
  decay = c(0.08, 0.16, 0.32, 1, 0.16, 0.16),
  form = c(
    "exponential",
    "exponential",
    "exponential",
    "power",
    "exponential",
    "exponential"
  ),
  parent_odds = c(rep(parent_odds, 4), 1, 4 * parent_odds)
)

# read inputs -------------------------------------------------------------

read_homes <- function(area) {
  file.path(
    "input_data/census",
    paste0("student_homes_", area, "_2024.gpkg")
  ) |>
    sf::st_read(quiet = TRUE)
}
block_groups <- read_homes("block_group")
tracts <- read_homes("tract") |> sf::st_drop_geometry()
centers <- data.table::fread(
  "input_data/census/block_group_centers_2020.csv",
  colClasses = c(geoid = "character"),
  data.table = FALSE
)
households <- data.table::fread(
  "input_data/census/households_2020.csv",
  colClasses = c(geoid = "character"),
  data.table = FALSE
)
rates <- data.table::fread(
  "input_data/census/student_rates_2024.csv",
  data.table = FALSE
)
colleges <- data.table::fread(
  "input_data/colleges/college_headcount.csv",
  data.table = FALSE
)
ages <- data.table::fread(
  "input_data/colleges/college_ages.csv",
  data.table = FALSE
)

basemap_file <- "input_data/basemap/whatcom_2024.gpkg"
roads <- sf::st_read(basemap_file, layer = "roads", quiet = TRUE)

# estimate WWU students ---------------------------------------------------

estimates <- estimate_wwu_students(
  block_groups,
  centers,
  households,
  rates,
  colleges,
  ages,
  roads,
  scenarios
)
wwu_block_groups <- estimates$areas
wwu_tracts <- wwu_block_groups |>
  sf::st_drop_geometry() |>
  sum_to_tracts(tracts)

# save tables -------------------------------------------------------------

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# Block groups are inputs for the travel time step. Report tracts or larger:
# most block group counts have a margin of error above half of the estimate.
sf::st_write(
  wwu_block_groups,
  "output/tables/wwu_students_block_group.gpkg",
  delete_dsn = TRUE,
  quiet = TRUE
)
wwu_tracts[order(-wwu_tracts$wwu_students), ] |>
  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), \(x) round(x, 1))) |>
  data.table::fwrite("output/tables/wwu_students_tract.csv")

# plot raw counts and estimates for each college --------------------------

methods <- estimates$by_college
methods <- methods[methods$method %in% c("raw", "weak", "medium", "strong"), ]

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
ggplot2::ggsave(
  "output/figures/college_students_distance.png",
  plot_distance_curves(methods, colleges),
  width = 10,
  height = 8,
  dpi = 200,
  bg = "white"
)
ggplot2::ggsave(
  "output/figures/college_students_map.png",
  map_methods(
    methods,
    colleges,
    wwu_block_groups,
    basemap_file
  ),
  width = 11,
  height = 9.7,
  dpi = 200,
  bg = "white"
)
ggplot2::ggsave(
  "output/figures/wwu_rental_correction_map.png",
  map_correction(
    wwu_block_groups,
    colleges,
    basemap_file
  ),
  width = 11,
  height = 5.6,
  dpi = 200,
  bg = "white"
)
