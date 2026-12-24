# source functions --------------------------------------------------------

source("data_prep/get_wwu_classes.R")
source("data_prep/get_student_homes.R")

# get class schedules -----------------------------------------------------

wwu_class_list <- list(
  fall_2026 = "202640",
  spring_2026 = "202620",
  fall_2025 = "202540",
  winter_2026 = "202610",
  winter_2027 = "202710"
)

output_dir <- "input_data/class_schedule/"

download_wwu_list(
  term_list = wwu_class_list,
  output_dir = output_dir
)

# get student home areas --------------------------------------------------

download_student_homes(
  output_dir = "input_data/census",
  year = 2024L # most recent census data
)
