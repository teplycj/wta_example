# Estimate where WWU students live from Census counts of all college students.
# Run data_prep/prep_data.R first.

source("analysis/student_allocation.R")
source("analysis/plot_student_allocation.R")

# Distance effect per km. "medium" is the main estimate.
decay <- c(weak = 0.1, medium = 0.2, strong = 0.4)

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
renters <- data.table::fread(
  "input_data/census/young_renters_2020.csv",
  colClasses = c(geoid = "character"),
  data.table = FALSE
)
colleges <- data.table::fread(
  "input_data/colleges/college_headcount.csv",
  data.table = FALSE
)

# estimate WWU students ---------------------------------------------------

wwu_block_groups <- estimate_wwu_students(
  block_groups,
  centers,
  renters,
  colleges,
  decay
)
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

methods <- compare_methods(wwu_block_groups, centers, colleges, decay)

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
    "input_data/basemap/whatcom_2024.gpkg"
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
    "input_data/basemap/whatcom_2024.gpkg"
  ),
  width = 11,
  height = 5.6,
  dpi = 200,
  bg = "white"
)
