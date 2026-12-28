# Find how many WWU students can ride before buses are full, before and after
# June 14, 2026. Run analysis/run_campus_access.R first. Needs Java 21.

# Java memory must be set before r5r loads.
options(java.parameters = "-Xmx4G")

source("analysis/campus_access.R")
source("analysis/bus_capacity.R")
source("analysis/plot_student_allocation.R")
source("analysis/plot_bus_capacity.R")

# Students who live closer than this walk to class.
walk_to_class <- 15
# Most riders on one bus. WTA buses have about 37 seats.
capacity <- 60
# Share of class seats filled by students who come from home by bus. There is no
# public count, so the results cover a wide range.
bus_shares <- c(seq(0.02, 0.2, 0.02), 0.25, 0.3)
# The maps show one example day.
example_share <- 0.15

# read inputs -------------------------------------------------------------

periods <- data.frame(
  period = c("spring_2026", "fall_2026"),
  service_date = as.Date(c("2026-04-15", "2026-10-14"))
)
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
class_file <- "input_data/class_schedule/fall_2026.csv"
campus <- count_class_seats(class_file, buildings) |>
  locate_campus_center(buildings)
# Both dates are Wednesdays and use the same classes.
seats <- count_class_seats(class_file, buildings, weekdays = "wed")
class_seats <- tapply(seats$seats, seats$start_min, sum)

# plan trips --------------------------------------------------------------

days <- purrr::pmap(periods, \(period, service_date) {
  network_dir <- file.path("output/r5r", period)
  network <- r5r::build_network(network_dir, elevation = "NONE")
  on.exit(r5r::stop_r5(network))
  bus_day <- read_bus_day(file.path(network_dir, "gtfs.zip"), service_date)
  stop_walk <- measure_walks(network, campus, bus_day$stops, 120)[1, ]
  list(
    bus_day = plan_bus_day(bus_day, stop_walk),
    stop_walk = stop_walk,
    home_walk = measure_walks(network, homes, bus_day$stops, 30),
    walk_to_campus = measure_walks(network, homes, campus, 120)[, 1]
  )
}) |>
  stats::setNames(periods$period)

# The same students may ride on both dates.
near_stop <- purrr::map(days, \(x) apply(x$home_walk, 1, min) <= 30) |>
  purrr::reduce(`&`)
find_bus_students <- function(min_walk) {
  walks <- days$fall_2026$walk_to_campus <= min_walk
  ifelse(near_stop & !walks, areas$wwu_students, 0)
}

# load buses --------------------------------------------------------------

students <- find_bus_students(walk_to_class)

# The first two tests cover every bus share, for the chart.
tests <- list(
  main = list(capacity = capacity),
  room_for_45 = list(capacity = 45),
  walk_under_10_min = list(students = find_bus_students(10)),
  walk_under_20_min = list(students = find_bus_students(20)),
  arrive_up_to_30_early = list(early = seq(0, 30, 5)),
  wait_8_min_at_stop = list(stop_early = 8),
  latest_bus_from_any_stop = list(walk_weight = 1)
)
cases <- expand.grid(
  period = periods$period,
  share = bus_shares,
  test = names(tests),
  stringsAsFactors = FALSE
)
cases <- cases[
  cases$test %in% names(tests)[1:2] | cases$share %in% c(0.1, 0.2, 0.3),
]
results <- purrr::pmap(cases, \(period, share, test) {
  list(
    day = days[[period]],
    students = students,
    class_seats = class_seats,
    share = share
  ) |>
    utils::modifyList(tests[[test]]) |>
    do.call(what = simulate_day) |>
    summarize_loads()
}) |>
  purrr::list_rbind()
results <- cbind(cases[c("test", "period", "share")], results)

# look at one example day -------------------------------------------------

example <- purrr::map(
  days,
  \(day) simulate_day(day, students, class_seats, example_share, capacity)
)
passed_stops <- purrr::imap(example, \(loaded, period) {
  stops <- days[[period]]$bus_day$stops
  passed <- tapply(
    loaded$riders,
    factor(loaded$passed_at, levels = seq_len(nrow(stops))),
    sum,
    default = 0
  )
  data.frame(period = period, stops, passed_up = as.numeric(passed))
}) |>
  purrr::list_rbind()
passed_stops <- passed_stops[passed_stops$passed_up >= 1, ]

by_class_start <- purrr::imap(example, \(loaded, period) {
  split(loaded, loaded$class_start) |>
    purrr::map(summarize_loads) |>
    purrr::list_rbind(names_to = "class_start") |>
    data.frame(period = period)
}) |>
  purrr::list_rbind()
start_min <- as.numeric(by_class_start$class_start)
by_class_start$class_start <- sprintf(
  "%02d:%02d",
  start_min %/% 60,
  start_min %% 60
)

extra_buses <- purrr::map(
  days,
  \(day) test_extra_buses(day, students, class_seats, example_share, capacity)
) |>
  purrr::list_rbind(names_to = "period")

# count direct buses ------------------------------------------------------

corridors <- list(
  "Bellingham Station" = "1",
  "Lincoln St" = c("81", "596", "597", "598", "599", "600", "45", "46"),
  "Northern Samish Way" = c("601", "602", "603", "1064", "1065"),
  "32nd St" = c(619:629)
)
direct_buses <- expand.grid(
  corridor = names(corridors),
  period = periods$period,
  stringsAsFactors = FALSE
)
direct_buses$buses_per_hour <- purrr::pmap_dbl(
  direct_buses,
  \(corridor, period) {
    count_direct_buses(days[[period]], corridors[[corridor]])
  }
)

# save tables and figure --------------------------------------------------

save_table <- function(x, file) {
  x |>
    dplyr::mutate(dplyr::across(
      dplyr::where(is.double) & !dplyr::any_of(c("lat", "lon")),
      \(x) round(x, 2)
    )) |>
    data.table::fwrite(file.path("output/tables", file))
}
save_table(results, "bus_capacity_summary.csv")
save_table(
  passed_stops[order(-passed_stops$passed_up), ],
  "bus_capacity_stops.csv"
)
save_table(by_class_start, "bus_capacity_class_start.csv")
save_table(extra_buses, "bus_capacity_extra_buses.csv")
save_table(direct_buses, "bus_capacity_direct_buses.csv")

ggplot2::ggsave(
  "output/figures/bus_capacity.png",
  plot_bus_capacity(
    results,
    passed_stops,
    areas,
    campus,
    "input_data/basemap/whatcom_2024.gpkg",
    theme_allocation()
  ),
  width = 11,
  height = 11,
  dpi = 200,
  bg = "white"
)
