# Compare how early WWU students must leave home for class, before and after
# June 14, 2026. Run data_prep/prep_data.R and
# analysis/run_student_allocation.R first. Needs Java 21.

# Java memory must be set before r5r loads.
options(java.parameters = "-Xmx4G")

source("analysis/campus_access.R")
source("analysis/plot_student_allocation.R")
source("analysis/plot_campus_access.R")

# read inputs -------------------------------------------------------------

# One ordinary Wednesday per schedule, the same dates as the stop comparison.
con <- DBI::dbConnect(RSQLite::SQLite(), "output/wta_gtfs.sqlite")
periods <- DBI::dbGetQuery(
  con,
  "SELECT period, feed_file, service_date FROM period
   WHERE period IN ('spring_2026', 'fall_2026')"
)
DBI::dbDisconnect(con)
periods$service_date <- as.Date(periods$service_date, "%Y%m%d")

areas <- sf::st_read(
  "output/tables/wwu_students_block_group.gpkg",
  quiet = TRUE
)
centers <- data.table::fread(
  "input_data/census/block_group_centers_2020.csv",
  colClasses = c(geoid = "character"),
  data.table = FALSE
)
rows <- match(areas$geoid, centers$geoid)
homes <- data.frame(
  id = areas$geoid,
  lat = centers$latitude[rows],
  lon = centers$longitude[rows]
)
buildings <- data.table::fread(
  "input_data/osm/class_buildings.csv",
  data.table = FALSE
)

# Class times stay the same on both dates, so that only the buses change.
seats <- count_class_seats("input_data/class_schedule/fall_2026.csv", buildings)
spring_seats <- count_class_seats(
  "input_data/class_schedule/spring_2026.csv",
  buildings
)
sum_starts <- function(x) tapply(x$seats, x$start_min, sum)
start_seats <- sum_starts(seats)
class_starts <- as.numeric(names(start_seats))

campus <- rbind(
  locate_campus_center(seats, buildings),
  data.frame(
    id = c("north", "south"),
    lat = buildings$latitude[match(c("OM", "AW"), buildings$building)],
    lon = buildings$longitude[match(c("OM", "AW"), buildings$building)]
  )
)

# find trips --------------------------------------------------------------

walk_limits <- c(20, 30, 45)
trips <- purrr::pmap(periods, \(period, feed_file, service_date) {
  network <- build_bus_network(
    file.path("output/r5r", period),
    file.path("input_data/wta_schedule", feed_file),
    "input_data/osm/whatcom_2026-12-27.osm.pbf"
  )
  on.exit(r5r::stop_r5(network))
  purrr::map(walk_limits, \(max_walk) {
    find_trips(
      network,
      homes,
      # The other campus points test the main walking limit only.
      if (max_walk == 30) campus else campus[1, ],
      service_date,
      first_min = min(class_starts) - 180,
      last_min = max(class_starts),
      max_walk = max_walk
    )
  }) |>
    stats::setNames(paste0("walk_", walk_limits))
}) |>
  stats::setNames(periods$period)

compare_trips <- purrr::partial(
  compare_dates,
  ids = homes$id,
  start_min = class_starts
)

# compare dates -----------------------------------------------------------

before <- trips$spring_2026
after <- trips$fall_2026
access <- compare_trips(before$walk_30, after$walk_30)
get_students <- function(column) stats::setNames(areas[[column]], areas$geoid)
students <- get_students("wwu_students")

# A few rare class starts are only in one term; keep those of fall.
spring_starts <- sum_starts(spring_seats)[names(start_seats)] |>
  dplyr::coalesce(0) |>
  stats::setNames(names(start_seats))

student_tests <- c("weak", "strong", "power", "parents_equal", "parents_4x")
summaries <- c(
  list(
    main = summarize_access(access, students, start_seats),
    commuters = summarize_access(
      access,
      get_students("wwu_commuters"),
      start_seats
    ),
    spring_class_times = summarize_access(access, students, spring_starts),
    walk_20_min = summarize_access(
      compare_trips(before$walk_20, after$walk_20),
      students,
      start_seats
    ),
    walk_45_min = summarize_access(
      compare_trips(before$walk_45, after$walk_45),
      students,
      start_seats
    ),
    campus_north = summarize_access(
      compare_trips(before$walk_30, after$walk_30, point = "north"),
      students,
      start_seats
    ),
    campus_south = summarize_access(
      compare_trips(before$walk_30, after$walk_30, point = "south"),
      students,
      start_seats
    ),
    any_time_in_hour_before = summarize_access(
      compare_trips(before$walk_30, after$walk_30, early = 0:59),
      students,
      start_seats
    ),
    exactly_at_class_start = summarize_access(
      compare_trips(before$walk_30, after$walk_30, early = 0),
      students,
      start_seats
    )
  ),
  purrr::map(
    stats::setNames(student_tests, paste0("students_", student_tests)),
    \(x) {
      summarize_access(
        access,
        get_students(paste0("wwu_students_", x)),
        start_seats
      )
    }
  )
) |>
  purrr::list_rbind(names_to = "test")

by_class_start <- purrr::map(class_starts, \(start) {
  data.frame(
    class_start = sprintf("%02d:%02d", start %/% 60, start %% 60),
    seats = start_seats[[as.character(start)]],
    summarize_access(access[access$start_min == start, ], students, start_seats)
  )
}) |>
  purrr::list_rbind()

area_access <- average_class_starts(access, start_seats)
areas <- dplyr::left_join(areas, area_access, by = c(geoid = "id"))

# save tables -------------------------------------------------------------

save_table <- function(x, file) {
  x |>
    dplyr::mutate(dplyr::across(dplyr::where(is.numeric), \(x) round(x, 2))) |>
    data.table::fwrite(file.path("output/tables", file))
}
save_table(summaries, "campus_access_summary.csv")

save_table(by_class_start, "campus_access_class_start.csv")

save_table(area_access, "campus_access_block_group.csv")

sf::st_write(
  areas,
  "output/tables/campus_access_block_group.gpkg",
  delete_dsn = TRUE,
  quiet = TRUE
)

# draw figure -------------------------------------------------------------

ggplot2::ggsave(
  "output/figures/campus_access_change.png",
  plot_campus_access(
    areas,
    campus[1, ],
    "input_data/basemap/whatcom_2024.gpkg",
    theme_allocation()
  ),
  width = 11,
  height = 7.4,
  dpi = 200,
  bg = "white"
)
