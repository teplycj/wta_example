# Compare weekday bus service at each stop before and after June 14, 2026.
# Run data_prep/prep_data.R first.

source("analysis/stop_change.R")
source("analysis/map_stop_change.R")

# measure and compare service ---------------------------------------------

# Spring 2026 is the baseline, not fall 2025: four Electric Ave stops lost
# service in February 2026, before the June change.
bus_service <- read_stop_service("output/wta_gtfs.sqlite")
stop_change <- compare_stop_service(
  bus_service$service,
  bus_service$stops,
  before = "spring_2026",
  after = "fall_2026"
)

# save tables -------------------------------------------------------------

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# The GeoPackage is for ArcGIS; the CSV is for Excel.
sf::st_write(
  stop_change,
  "output/tables/stop_change.gpkg",
  delete_dsn = TRUE,
  quiet = TRUE
)
data.table::fwrite(
  sf::st_drop_geometry(stop_change),
  "output/tables/stop_change.csv"
)

# draw map ----------------------------------------------------------------

# Campus core is stops 14 (Viking Union), 18 (Haggard Hall) and 1091 (Performing
# Arts Center). The label counts trips that stop at any of them, because some
# Haggard Hall trips changed from drop-off only to boarding.
map_labels <- data.frame(
  label = c(
    paste(
      "Campus core: 249 to 252 trips",
      "stop there. Viking Union stop",
      "appears moved about 130 m.",
      sep = "\n"
    ),
    "Samish Way\nup to 33 more trips per stop",
    "Edgemoor and Chuckanut Dr\n11 stops lost 11 trips each",
    "Fielding Ave\n2 stops lost service"
  ),
  lon = c(-122.4895, -122.4675, -122.4970, -122.4700),
  lat = c(48.7405, 48.7400, 48.7105, 48.7285),
  hjust = c(1, 0, 0, 0)
)

stop_map <- map_stop_change(
  stop_change,
  basemap_file = "input_data/basemap/whatcom_2024.gpkg",
  labels = map_labels,
  title = "Bus service moved toward Samish Way and Lincoln St in 2026",
  subtitle = paste(
    "Change in weekday trips that riders can board at each stop,",
    "Wed Apr 15 to Wed Oct 14, 2026"
  ),
  caption = paste(
    "Source: WTA GTFS schedules; US Census TIGER/Line 2024.",
    "Scheduled service only, not ridership or on-time performance.",
    "\nIncludes smaller September 2026 changes."
  )
)
ggplot2::ggsave(
  "output/figures/stop_change_map.png",
  stop_map,
  width = 11,
  height = 7.8,
  dpi = 200,
  bg = "white"
)
