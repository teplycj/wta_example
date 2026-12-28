# source functions --------------------------------------------------------

source("data_prep/get_wwu_classes.R")
source("data_prep/get_student_homes.R")
source("data_prep/get_block_group_centers.R")
source("data_prep/get_households.R")
source("data_prep/get_student_rates.R")
source("data_prep/get_colleges.R")
source("data_prep/load_gtfs.R")
source("data_prep/get_basemap.R")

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

download_block_group_centers(
  output_file = "input_data/census/block_group_centers_2020.csv"
)

download_households(
  output_file = "input_data/census/households_2020.csv"
)

# College students per household, from ACS person records.
download_student_rates(
  output_file = "input_data/census/student_rates_2024.csv"
)

# get college headcounts --------------------------------------------------

# All colleges with a campus in Whatcom County. The years match the ACS period.
college_ids <- c(
  wwu = 237011,
  whatcom_cc = 237039,
  bellingham_tech = 234696,
  northwest_indian = 380377
)

download_colleges(
  unit_ids = college_ids,
  years = 2020:2024,
  output_file = "input_data/colleges/college_headcount.csv"
)

download_college_ages(
  unit_ids = college_ids,
  years = c(2021, 2023),
  output_file = "input_data/colleges/college_ages.csv"
)

# load bus schedules ------------------------------------------------------

# One ordinary Wednesday per feed. Summer is loaded only to show when a stop
# gained or lost service; WWU is not in regular session.
gtfs_periods <- data.frame(
  period = c("fall_2025", "spring_2026", "summer_2026", "fall_2026"),
  feed_file = c(
    "wta_20250921_20260131.zip",
    "wta_20260201_20260613.zip",
    "wta_20260614_20260919.zip",
    "wta_20260920_20270206.zip"
  ),
  service_date = as.Date(c(
    "2025-10-15",
    "2026-04-15",
    "2026-07-15",
    "2026-10-14"
  )),
  in_session = c(TRUE, TRUE, FALSE, TRUE)
)

load_gtfs_feeds(
  periods = gtfs_periods,
  gtfs_dir = "input_data/wta_schedule",
  events_dir = "input_data/wwu_events",
  db_file = "output/wta_gtfs.sqlite"
)

# get map background ------------------------------------------------------

download_basemap(output_file = "input_data/basemap/whatcom_2024.gpkg")
