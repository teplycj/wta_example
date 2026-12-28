# Requires: cli, data.table, dplyr, purrr, r5r (with Java 21), zip

#' Count in-person seats by building and class start
#'
#' Uses face-to-face classes at the class buildings on the main campus, Monday
#' to Friday. Online, hybrid and untimed classes are left out. A seat counts
#' once for each weekly meeting.
#'
#' @param class_file CSV from `download_wwu_list()`.
#' @param buildings Data frame with `building`, `latitude` and `longitude`.
#' @param weekdays Days to count.
#' @return A data frame with `building`, `start_min` (minutes after midnight)
#'   and `seats`.
count_class_seats <- function(
  class_file,
  buildings,
  weekdays = c("mon", "tue", "wed", "thu", "fri")
) {
  classes <- data.table::fread(class_file, data.table = FALSE)
  in_person <- classes$method == "Face to Face Instruction" &
    classes$campus == "Main Campus" &
    classes$building %in% buildings$building &
    !is.na(classes$begin)
  # Some sections have two rows for one meeting, such as two rooms.
  meetings <- classes[in_person, c("crn", "begin", weekdays)]
  classes <- classes[in_person, ][!duplicated(meetings), ]
  seats <- data.frame(
    building = classes$building,
    start_min = classes$begin %/% 100 * 60 + classes$begin %% 100,
    seats = classes$enrolled * rowSums(classes[weekdays])
  )
  seats <- seats[seats$seats > 0, ]
  stats::aggregate(seats ~ building + start_min, seats, sum)
}

#' Find the center of in-person classes
#' @param seats Data frame from `count_class_seats()`.
#' @param buildings Data frame with `building`, `latitude` and `longitude`.
#' @return A one-row data frame with `id`, `lat` and `lon`, for `r5r`.
locate_campus_center <- function(seats, buildings) {
  rows <- match(seats$building, buildings$building)
  data.frame(
    id = "campus",
    lat = stats::weighted.mean(buildings$latitude[rows], seats$seats),
    lon = stats::weighted.mean(buildings$longitude[rows], seats$seats)
  )
}

#' Write a GTFS feed that keeps riders on the bus between trips
#'
#' WTA often ends a trip at a turnaround and starts the next one with the same
#' bus. Riders can stay on, but `r5r` sees a transfer that is too short and
#' makes them wait for the next bus. This joins such trips. A joined trip keeps
#' the route of its first part.
#'
#' @param feed_file Zipped GTFS feed.
#' @param output_file Zipped feed to create.
#' @param max_gap Longest stop between two joined trips, in minutes.
#' @return `output_file`, invisibly.
join_through_trips <- function(feed_file, output_file, max_gap = 3) {
  feed_dir <- tempfile("gtfs_")
  on.exit(unlink(feed_dir, recursive = TRUE), add = TRUE)
  utils::unzip(feed_file, exdir = feed_dir)
  read_table <- function(table) {
    data.table::fread(
      file.path(feed_dir, paste0(table, ".txt")),
      colClasses = "character",
      data.table = FALSE
    )
  }
  to_minutes <- function(x) {
    parts <- data.table::tstrsplit(x, ":", fixed = TRUE, type.convert = TRUE)
    parts[[1]] * 60 + parts[[2]] + parts[[3]] / 60
  }

  times <- read_table("stop_times")
  times$stop_sequence <- as.integer(times$stop_sequence)
  times <- times[order(times$trip_id, times$stop_sequence), ]
  first <- times[!duplicated(times$trip_id), ]
  last <- times[!duplicated(times$trip_id, fromLast = TRUE), ]

  trips <- read_table("trips")
  trips <- trips[trips$trip_id %in% first$trip_id, ]
  trips$start <- to_minutes(first$departure_time)[
    match(trips$trip_id, first$trip_id)
  ]
  trips <- trips[order(trips$service_id, trips$block_id, trips$start), ]
  before <- trips[-nrow(trips), ]
  after <- trips[-1, ]
  before_end <- last[match(before$trip_id, last$trip_id), ]
  after_start <- first[match(after$trip_id, first$trip_id), ]
  gap <- after$start - to_minutes(before_end$arrival_time)
  joined <- c(
    FALSE,
    before$service_id == after$service_id &
      before$block_id == after$block_id &
      before$block_id != "" &
      before_end$stop_id == after_start$stop_id &
      gap >= 0 &
      gap <= max_gap
  )
  # Every trip in a run of joined trips takes the ID of the first one.
  trips$new_id <- trips$trip_id[!joined][cumsum(!joined)]

  # The bus stops once at the join: people get off, then others get on.
  ends <- match(trips$trip_id[which(joined) - 1], times$trip_id) +
    as.integer(table(times$trip_id)[trips$trip_id[which(joined) - 1]]) -
    1L
  starts <- match(trips$trip_id[joined], times$trip_id)
  stopifnot(times$stop_id[ends] == times$stop_id[starts])
  boarding <- c("departure_time", "pickup_type")
  times[ends, boarding] <- times[starts, boarding]
  times <- times[-starts, ]

  position <- match(times$trip_id, trips$trip_id)
  times <- times[order(position, times$stop_sequence), ]
  times$trip_id <- trips$new_id[sort(position)]
  times$stop_sequence <- stats::ave(
    seq_len(nrow(times)),
    times$trip_id,
    FUN = seq_along
  )
  trips <- trips[!joined, setdiff(names(trips), c("start", "new_id"))]

  write_table <- function(x, table) {
    data.table::fwrite(x, file.path(feed_dir, paste0(table, ".txt")))
  }
  time_columns <- c(
    "trip_id",
    "arrival_time",
    "departure_time",
    "stop_id",
    "stop_sequence",
    "pickup_type",
    "drop_off_type"
  )
  write_table(times[time_columns], "stop_times")
  write_table(trips[setdiff(names(trips), "shape_id")], "trips")
  tables <- c(
    "agency",
    "calendar",
    "calendar_dates",
    "routes",
    "stops",
    "stop_times",
    "trips"
  )
  zip::zip(
    normalizePath(output_file, mustWork = FALSE),
    files = file.path(feed_dir, paste0(tables, ".txt")),
    mode = "cherry-pick"
  )
  cli::cli_inform("Joined {sum(joined)} trips in {.file {feed_file}}.")
  invisible(output_file)
}

#' Build an `r5r` network for one bus schedule
#' @param network_dir Folder to create for the network files.
#' @param feed_file Zipped GTFS feed.
#' @param street_file OpenStreetMap extract, in PBF format.
#' @return An `r5r` network.
build_bus_network <- function(network_dir, feed_file, street_file) {
  unlink(network_dir, recursive = TRUE)
  dir.create(network_dir, recursive = TRUE)
  file.copy(street_file, file.path(network_dir, "streets.osm.pbf"))
  join_through_trips(feed_file, file.path(network_dir, "gtfs.zip"))
  r5r::build_network(network_dir, elevation = "NONE")
}

#' Find the fastest trip to campus for every departure minute
#'
#' @param network Network from `build_bus_network()`.
#' @param homes Data frame with `id`, `lat` and `lon`.
#' @param campus Data frame of campus points, with `id`, `lat` and `lon`.
#' @param service_date Date of travel.
#' @param first_min,last_min First and last departure, in minutes after
#'   midnight.
#' @param max_walk Longest walk to the first stop, and from the last, in
#'   minutes.
#' @param max_trip Longest trip in minutes, with the wait.
#' @return A data frame with `id`, `campus`, `leave_min` and `arrive_min`.
find_trips <- function(
  network,
  homes,
  campus,
  service_date,
  first_min,
  last_min,
  max_walk = 30,
  max_trip = 180
) {
  midnight <- as.POSIXct(
    paste(service_date, "00:00"),
    tz = "America/Los_Angeles"
  )
  trips <- r5r::expanded_travel_time_matrix(
    network,
    origins = homes,
    destinations = campus,
    mode = c("WALK", "TRANSIT"),
    departure_datetime = midnight + first_min * 60,
    time_window = last_min - first_min,
    max_walk_time = max_walk,
    max_trip_duration = max_trip,
    walk_speed = 4.8,
    draws_per_minute = 1
  ) |>
    as.data.frame()
  trips <- trips[!is.na(trips$total_time), ]
  clock <- data.table::tstrsplit(trips$departure_time, ":", type.convert = TRUE)
  leave_min <- clock[[1]] * 60 + clock[[2]]
  data.frame(
    id = trips$from_id,
    campus = trips$to_id,
    leave_min = leave_min,
    arrive_min = leave_min + trips$total_time
  )
}

#' Find how early people must leave for each class start
#'
#' With an hourly bus, one minute late on campus means leaving an hour earlier.
#' The results are therefore kept for each target in `early`, to average later.
#' The average also shows the value of more frequent buses.
#'
#' @param trips Data frame from `find_trips()`, for one campus point.
#' @param ids Areas to report, including those without a trip.
#' @param start_min Class starts, in minutes after midnight.
#' @param early Minutes to be on campus before the class.
#' @return A data frame with `id`, `start_min`, `early` and `lead_min`.
#'   `lead_min` is the time from the last useful departure to the class start,
#'   or `NA` without a trip.
find_lead_times <- function(trips, ids, start_min, early = 0:15) {
  minutes <- seq(min(start_min) - max(early), max(start_min))
  id <- factor(trips$id, levels = ids)
  arrive <- factor(
    pmax(ceiling(round(trips$arrive_min, 3)), min(minutes)),
    levels = minutes
  )
  # For each area, the last departure that arrives by each minute.
  leave <- tapply(trips$leave_min, list(arrive, id), max)
  leave[is.na(leave)] <- -Inf
  leave <- apply(leave, 2, cummax)
  leave[is.infinite(leave)] <- NA
  targets <- expand.grid(id = ids, start_min = start_min, early = early)
  targets$id <- as.character(targets$id)
  column <- match(targets$id, ids)
  row <- match(targets$start_min - targets$early, minutes)
  targets$lead_min <- targets$start_min - leave[cbind(row, column)]
  targets
}

#' Compare two dates for each area and class start
#'
#' @param before_trips,after_trips Data frames from `find_trips()`.
#' @param ids,start_min,early See `find_lead_times()`.
#' @param point Campus point to use.
#' @return A data frame with one row per `id` and `start_min`. Lead times are
#'   means over the targets with a trip on both dates. `trip_before` and
#'   `trip_after` are the shares of targets with a trip.
compare_dates <- function(
  before_trips,
  after_trips,
  ids,
  start_min,
  early = 0:15,
  point = "campus"
) {
  find_leads <- function(trips) {
    trips <- trips[trips$campus == point, ]
    find_lead_times(trips, ids, start_min, early)
  }
  before <- find_leads(before_trips)
  after <- find_leads(after_trips)
  keys <- c("id", "start_min", "early")
  stopifnot(identical(before[keys], after[keys]))
  both <- !is.na(before$lead_min) & !is.na(after$lead_min)
  data.frame(
    before[c("id", "start_min")],
    lead_before = ifelse(both, before$lead_min, NA),
    lead_after = ifelse(both, after$lead_min, NA),
    trip_before = as.numeric(!is.na(before$lead_min)),
    trip_after = as.numeric(!is.na(after$lead_min))
  ) |>
    dplyr::summarise(
      dplyr::across(dplyr::everything(), \(x) mean_or_na(x)),
      .by = c("id", "start_min")
    )
}

#' Mean without missing values, or `NA` if all values are missing
#' @param x Numeric vector.
#' @param weights Weights, or `NULL` for a plain mean.
#' @return One number.
mean_or_na <- function(x, weights = NULL) {
  if (is.null(weights)) {
    weights <- rep(1, length(x))
  }
  keep <- !is.na(x) & weights > 0
  if (!any(keep)) {
    return(NA_real_)
  }
  stats::weighted.mean(x[keep], weights[keep])
}

#' Average the class starts for each area
#' @param access Data frame from `compare_dates()`.
#' @param start_seats Named vector of seats for each class start.
#' @return A data frame with one row per area.
average_class_starts <- function(access, start_seats) {
  columns <- grep("_(before|after)$", names(access), value = TRUE)
  areas <- split(access, access$id) |>
    purrr::map(\(x) {
      seats <- as.numeric(start_seats[as.character(x$start_min)])
      purrr::map(x[columns], \(column) mean_or_na(column, seats)) |>
        as.data.frame()
    }) |>
    purrr::list_rbind(names_to = "id")
  areas$lead_change <- areas$lead_after - areas$lead_before
  areas
}

#' Summarize the change for all students
#'
#' @param access Data frame from `compare_dates()`.
#' @param students Named vector of students in each area.
#' @param start_seats Named vector of seats for each class start.
#' @param minutes Change in lead time that counts as better or worse.
#' @return A one-row data frame. Shares are percentages of class trips: each
#'   student counts once, spread over the class starts.
summarize_access <- function(access, students, start_seats, minutes = 5) {
  weights <- as.numeric(students[access$id]) *
    as.numeric(start_seats[as.character(access$start_min)])
  stopifnot(!anyNA(weights))
  weights <- weights / sum(weights)
  change <- access$lead_after - access$lead_before
  share <- function(x) 100 * sum(weights[which(x)])
  data.frame(
    lead_before = mean_or_na(access$lead_before, weights),
    lead_after = mean_or_na(access$lead_after, weights),
    shorter_pct = share(change <= -minutes),
    longer_pct = share(change >= minutes),
    no_trip_before_pct = 100 * sum(weights * (1 - access$trip_before)),
    no_trip_after_pct = 100 * sum(weights * (1 - access$trip_after))
  )
}
