# Find how many WWU students can ride before buses are full, before and after
# June 14, 2026. Run analysis/run_campus_access.R first. Needs Java 21.

# Java memory must be set before r5r loads.
options(java.parameters = "-Xmx4G")

source("analysis/campus_access.R")
source("analysis/bus_capacity.R")
source("analysis/student_trips.R")
source("analysis/plot_student_allocation.R")
source("analysis/plot_bus_capacity.R")

# Most riders on one bus. WTA buses have about 37 seats.
capacity <- 60
# Students who take the bus to campus in one day. There is no public count, so
# the results cover a wide range.
rider_levels <- seq(500, 6000, 500)
test_levels <- c(2000, 3000, 4000)
# A rough estimate of the real number. WWU pays WTA $600,000 a year at 40 to 50
# cents a ride. The other numbers are guesses: share of rides on class days,
# class days, directions, boardings per trip and share of trips to campus.
likely_riders <- c(
  low = 600000 / 0.5 * 0.75 / 150 / 2 / 1.15 * 0.75,
  high = 600000 / 0.4 * 0.9 / 150 / 2 / 1.1 * 0.9
)
# The maps show one example day.
example_riders <- 3000
# Longest walk to class, in minutes. Some students bike this far.
max_walk <- 120
# Main case of the model. The shares and times are assumptions; see the tests.
settings <- list(
  schedule = "spread",
  drive_share = 0.25,
  car_share = 1,
  per_minute = 0.1,
  always_walk = 10,
  capacity = capacity,
  early = c(0, 5, 10, 15),
  stop_early = 3,
  walk_weight = 2
)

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

# find the first class of each student ------------------------------------

meetings <- read_meetings(class_file, buildings)
n_students <- round(sum(areas$wwu_students))
schedules <- purrr::map(c(spread = 0, compact = 3), \(same_day) {
  set.seed(2026)
  assign_classes(meetings, n_students, same_day)
})
# Both dates are Wednesdays and use the same classes.
first_classes <- purrr::map(schedules, \(x) {
  count_first_classes(meetings, x, "wed")
})
class_days <- purrr::map(c("mon", "tue", "wed", "thu", "fri"), \(weekday) {
  on_campus <- purrr::map_dbl(schedules, \(x) {
    sum(count_first_classes(meetings, x, weekday))
  })
  data.frame(
    weekday = weekday,
    class_seats = sum(meetings$enrolled[meetings[[weekday]]]),
    students_spread = on_campus[["spread"]],
    students_compact = on_campus[["compact"]]
  )
}) |>
  purrr::list_rbind()

# plan trips --------------------------------------------------------------

days <- purrr::pmap(periods, \(period, service_date) {
  network_dir <- file.path("output/r5r", period)
  network <- r5r::build_network(network_dir, elevation = "NONE")
  on.exit(r5r::stop_r5(network))
  bus_day <- read_bus_day(file.path(network_dir, "gtfs.zip"), service_date)
  stop_walk <- measure_minutes(network, campus, bus_day$stops, 120)[1, ]
  home_walk <- measure_minutes(network, homes, bus_day$stops, 30)
  # Nobody waits at a campus stop for a bus to campus.
  home_walk[, stop_walk <= settings$always_walk] <- Inf
  list(
    bus_day = plan_bus_day(bus_day, stop_walk),
    stop_walk = stop_walk,
    home_walk = home_walk,
    walk = measure_minutes(network, homes, campus, max_walk)[, 1],
    drive = measure_minutes(network, homes, campus, 120, "CAR")[, 1]
  )
}) |>
  stats::setNames(periods$period)

# split students by way to travel -----------------------------------------

targets <- list_targets(first_classes$spread)
plans <- purrr::map(days, \(day) plan_day(day, targets))
# Riders are the same on both dates, so that only the buses change. The bus
# time is the mean of the two dates.
bus_minutes <- purrr::map(plans, \(x) measure_bus_minutes(x, nrow(areas)))
minutes <- cbind(
  walk = days$fall_2026$walk,
  bus = (bus_minutes$spring_2026 + bus_minutes$fall_2026) / 2,
  # Islands and other areas without a route here have no walk or bus either.
  drive = pmin(days$fall_2026$drive, 120)
)
students <- purrr::map(first_classes, \(x) {
  areas$wwu_students / sum(areas$wwu_students) * sum(x)
})

# load buses --------------------------------------------------------------

# The first two tests cover every number of riders, for the chart.
tests <- list(
  main = list(),
  room_for_45 = list(capacity = 45),
  classes_on_fewer_days = list(schedule = "compact"),
  drivers_15_pct = list(drive_share = 0.15),
  drivers_35_pct = list(drive_share = 0.35),
  no_car_41_pct_everywhere = list(car_share = 0.59),
  walk_if_under_15_min = list(always_walk = 15),
  travel_time_matters_less = list(per_minute = 0.05),
  travel_time_matters_more = list(per_minute = 0.15),
  arrive_up_to_30_early = list(early = seq(0, 30, 5)),
  wait_8_min_at_stop = list(stop_early = 8),
  latest_bus_from_any_stop = list(walk_weight = 1)
)
cases <- expand.grid(
  period = periods$period,
  test = names(tests),
  stringsAsFactors = FALSE
)
results <- purrr::pmap(cases, \(period, test) {
  now <- utils::modifyList(settings, tests[[test]])
  levels <- if (test %in% names(tests)[1:2]) rider_levels else test_levels
  day_plans <- plan_day(
    days[[period]],
    list_targets(first_classes[[now$schedule]], now$early),
    stop_early = now$stop_early,
    walk_weight = now$walk_weight
  )
  purrr::map(levels, \(bus_riders) {
    area_riders <- estimate_bus_riders(
      minutes,
      students[[now$schedule]],
      bus_riders,
      now$drive_share,
      car_share = now$car_share,
      per_minute = now$per_minute,
      always_walk = now$always_walk
    )
    loaded <- simulate_day(
      days[[period]],
      day_plans,
      area_riders,
      now$capacity
    )
    data.frame(
      test = test,
      period = period,
      bus_riders = bus_riders,
      summarize_loads(loaded)
    )
  }) |>
    purrr::list_rbind()
}) |>
  purrr::list_rbind()

# look at one example day -------------------------------------------------

weights <- fit_mode_weights(
  minutes,
  students$spread,
  example_riders,
  settings$drive_share * sum(students$spread)
)
modes <- split_modes(minutes, students$spread, weights)
riders <- modes[, "bus"]
example <- purrr::map2(days, plans, \(day, day_plans) {
  simulate_day(day, day_plans, riders, capacity)
})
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

extra_buses <- purrr::map2(days, plans, \(day, day_plans) {
  test_extra_buses(day, day_plans, riders, capacity)
}) |>
  purrr::list_rbind(names_to = "period")

# Test what happens when riders leave the bus because it is often full.
avoiding <- purrr::map2(days, plans, \(day, day_plans) {
  avoid_full_buses(day, day_plans, capacity, find_riders = \(extra_minutes) {
    minutes[, "bus"] <- minutes[, "bus"] + extra_minutes
    split_modes(minutes, students$spread, weights)[, "bus"]
  }) |>
    summarize_loads()
}) |>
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
avoiding <- cbind(
  test = "riders_avoid_full_buses",
  period = avoiding$period,
  bus_riders = example_riders,
  avoiding[-1]
)
save_table(rbind(results, avoiding), "bus_capacity_summary.csv")
save_table(class_days, "class_days.csv")
save_table(
  data.frame(geoid = areas$geoid, minutes = minutes, students = modes),
  "travel_modes_block_group.csv"
)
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
    likely_riders,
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
ggplot2::ggsave(
  "output/figures/travel_modes.png",
  plot_travel_modes(minutes, modes, theme_allocation()),
  width = 9,
  height = 5.5,
  dpi = 200,
  bg = "white"
)
