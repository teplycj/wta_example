# Requires: data.table, purrr, r5r (with Java 21)

#' Read the bus stops of every trip on one date
#'
#' @param feed_file Zipped GTFS feed from `join_through_trips()`.
#' @param service_date Date of travel.
#' @return A list. `visits` has one row for each stop of each trip, in order,
#'   with `trip`, `stop` (row of `stops`), `arrive`, `depart` (minutes after
#'   midnight), `board` and `alight`. `stops` has `id`, `name`,
#'   `lat` and `lon`.
read_bus_day <- function(feed_file, service_date) {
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

  day <- format(service_date, "%Y%m%d")
  weekday <- tolower(weekdays(service_date))
  calendar <- read_table("calendar")
  runs <- calendar[[weekday]] == "1" &
    calendar$start_date <= day &
    calendar$end_date >= day
  changes <- read_table("calendar_dates")
  changes <- changes[changes$date == day, ]
  services <- calendar$service_id[runs] |>
    union(changes$service_id[changes$exception_type == "1"]) |>
    setdiff(changes$service_id[changes$exception_type == "2"])

  trips <- read_table("trips")
  times <- read_table("stop_times")
  times <- times[
    times$trip_id %in% trips$trip_id[trips$service_id %in% services],
  ]
  times <- times[order(times$trip_id, as.integer(times$stop_sequence)), ]
  stops <- read_table("stops")
  stops <- stops[stops$stop_id %in% times$stop_id, ]

  list(
    visits = data.frame(
      trip = match(times$trip_id, unique(times$trip_id)),
      stop = match(times$stop_id, stops$stop_id),
      arrive = to_minutes(times$arrival_time),
      depart = to_minutes(times$departure_time),
      board = times$pickup_type != "1",
      alight = times$drop_off_type != "1"
    ),
    stops = data.frame(
      id = stops$stop_id,
      name = stops$stop_name,
      lat = as.numeric(stops$stop_lat),
      lon = as.numeric(stops$stop_lon)
    )
  )
}

#' Get walking or driving times between places
#'
#' @param network Network from `build_bus_network()`.
#' @param places,stops Data frames with `id`, `lat` and `lon`.
#' @param max_minutes Longest trip. Longer trips are `Inf`.
#' @param mode `"WALK"` or `"CAR"`. Driving times leave out traffic and parking.
#' @return A matrix of minutes, with one row per place and one column per stop.
measure_minutes <- function(
  network,
  places,
  stops,
  max_minutes,
  mode = "WALK"
) {
  walks <- r5r::travel_time_matrix(
    network,
    origins = places,
    destinations = stops,
    mode = mode,
    departure_datetime = as.POSIXct(
      "2026-10-14 12:00",
      tz = "America/Los_Angeles"
    ),
    max_trip_duration = max_minutes,
    walk_speed = 4.8
  ) |>
    as.data.frame()
  # For walks, `r5r` can return the two ends in the other order.
  if (!all(walks$from_id %in% places$id)) {
    names(walks)[1:2] <- c("to_id", "from_id")
  }
  minutes <- matrix(
    Inf,
    nrow(places),
    nrow(stops),
    dimnames = list(places$id, stops$id)
  )
  minutes[cbind(walks$from_id, walks$to_id)] <- walks$travel_time_p50
  minutes
}

#' Find the fastest way to campus from every bus
#'
#' Works back from the last bus of the day. For each stop of each trip it finds
#' when a rider who boards there reaches campus, and where to get off.
#'
#' @param bus_day List from `read_bus_day()`.
#' @param campus_walk Minutes to walk from each stop to campus.
#' @param max_walk Longest walk from the last stop, in minutes.
#' @param transfer_m Longest walk between two stops, in meters.
#' @return `bus_day` with more columns in `visits`: `campus_at` (arrival on
#'   campus for a rider who boards here), `off` (row where that rider gets
#'   off), `then` (stop of the next bus, or 0 to walk to campus), `then_walk`
#'   (minutes to that stop) and `done_at` (arrival on campus for a rider who
#'   gets off here). `best_later` is the earliest campus arrival with any later
#'   bus from the same stop.
plan_bus_day <- function(
  bus_day,
  campus_walk,
  max_walk = 30,
  transfer_m = 250
) {
  visits <- bus_day$visits
  stops <- bus_day$stops
  n <- nrow(visits)
  campus_walk[campus_walk > max_walk] <- Inf

  # Departures from each stop, in time order.
  can_board <- which(visits$board)
  can_board <- can_board[order(visits$depart[can_board])]
  departures <- split(
    can_board,
    factor(visits$stop[can_board], levels = seq_len(nrow(stops)))
  )

  # Stops within a short walk of each other. Streets are longer than lines.
  x <- stops$lon * 111320 * cos(mean(stops$lat) * pi / 180)
  y <- stops$lat * 110574
  distance <- as.matrix(stats::dist(cbind(x, y)))
  nearby <- purrr::map(seq_len(nrow(stops)), \(i) {
    which(distance[i, ] <= transfer_m)
  })
  walk_min <- 1 + distance * 1.3 / 80

  campus_at <- best_later <- done_at <- rep(Inf, n)
  best_from <- rep(Inf, n)
  off <- then <- rep(0L, n)
  then_walk <- rep(0, n)
  next_departure <- rep(NA_integer_, n)
  for (rows in departures) {
    next_departure[rows] <- c(rows[-1], NA)
  }
  departure_times <- purrr::map(departures, \(rows) visits$depart[rows])

  last <- c(visits$trip[-1] != visits$trip[-n], TRUE)
  arrive <- visits$arrive
  alight <- visits$alight
  stop <- visits$stop
  board <- visits$board
  for (row in order(visits$depart, seq_len(n), decreasing = TRUE)) {
    if (!last[row]) {
      # First, what happens to a rider who gets off at the following stop?
      k <- row + 1L
      if (alight[k]) {
        best <- arrive[k] + campus_walk[stop[k]]
        for (other in nearby[[stop[k]]]) {
          ready <- arrive[k] + walk_min[stop[k], other]
          first <- findInterval(
            ready,
            departure_times[[other]],
            left.open = TRUE
          ) +
            1L
          if (first <= length(departure_times[[other]])) {
            value <- best_from[departures[[other]][first]]
            if (value < best) {
              best <- value
              then[k] <- other
              then_walk[k] <- walk_min[stop[k], other]
            }
          }
        }
        done_at[k] <- best
      }
      if (done_at[k] <= campus_at[k]) {
        campus_at[row] <- done_at[k]
        off[row] <- k
      } else {
        campus_at[row] <- campus_at[k]
        off[row] <- off[k]
      }
    }
    if (board[row]) {
      later <- next_departure[row]
      best_later[row] <- if (is.na(later)) Inf else best_from[later]
      best_from[row] <- min(campus_at[row], best_later[row])
    }
  }
  bus_day$visits <- data.frame(
    visits,
    campus_at,
    off,
    then,
    then_walk,
    done_at,
    best_later
  )
  bus_day$departures <- departures
  bus_day
}

#' Choose the stop where riders wait
#'
#' Riders take the last bus that is on time, and come to the stop a few minutes
#' early. Among stops, they accept a longer trip to walk less.
#'
#' @param bus_day List from `plan_bus_day()`.
#' @param home_walk Matrix of minutes from each home area to each stop.
#' @param targets Times to be on campus, in minutes after midnight.
#' @param stop_early Minutes to be at the stop before the bus.
#' @param walk_weight Minutes of trip that riders accept to walk one minute
#'   less. Use 1 for the latest possible departure.
#' @return A data frame with one row per area and target: `area`, `target`,
#'   `leave`, `stop` and `ready` (time at the stop). `leave` is `-Inf` without a
#'   trip.
plan_riders <- function(
  bus_day,
  home_walk,
  targets,
  stop_early = 3,
  walk_weight = 2
) {
  purrr::map(targets, \(target) {
    last_bus <- purrr::map_dbl(bus_day$departures, \(rows) {
      on_time <- rows[bus_day$visits$campus_at[rows] <= target]
      if (length(on_time) > 0L) {
        max(bus_day$visits$depart[on_time])
      } else {
        -Inf
      }
    })
    score <- sweep(-walk_weight * home_walk, 2, last_bus, `+`)
    stop <- max.col(score, ties.method = "first")
    ready <- last_bus[stop] - stop_early
    data.frame(
      area = seq_along(stop),
      target = target,
      leave = ready - home_walk[cbind(seq_along(stop), stop)],
      stop = stop,
      ready = ready
    )
  }) |>
    purrr::list_rbind()
}

#' Load the buses of one day, with limited room
#'
#' Buses run in time order. Riders board the first useful bus with room; those
#' who came to the stop first board first. A bus that is full passes riders up.
#' They then take the faster of the next bus and walking to campus.
#'
#' @param bus_day List from `plan_bus_day()`.
#' @param riders Data frame with `area`, `stop`, `ready`, `target`,
#'   `class_start` and `riders`. Fractions of riders are allowed.
#' @param stop_walk Minutes to walk from each stop to campus.
#' @param capacity Most riders on one bus: one number, or one for each trip.
#' @return A data frame with `area`, `class_start`, `riders`, `arrive`,
#'   `passed_at` and `passed_by` (stop and trip of the first full bus, or `NA`)
#'   and `walked`. One row of `riders` can become several.
load_buses <- function(bus_day, riders, stop_walk, capacity) {
  visits <- bus_day$visits
  waiting <- vector("list", nrow(bus_day$stops))
  by_stop <- split(seq_len(nrow(riders)), riders$stop)
  waiting[as.integer(names(by_stop))] <- by_stop

  # Each group of riders is one position in these vectors.
  group <- list(
    area = riders$area,
    class_start = riders$class_start,
    ready = riders$ready,
    target = riders$target,
    riders = riders$riders,
    arrive = rep(Inf, nrow(riders)),
    passed_at = rep(NA_integer_, nrow(riders)),
    passed_by = rep(NA_integer_, nrow(riders)),
    walked = rep(FALSE, nrow(riders))
  )
  on_board <- rep(0, max(visits$trip))
  capacity <- rep_len(capacity, length(on_board))
  getting_off <- rep(0, nrow(visits))

  for (row in order(visits$depart, seq_len(nrow(visits)))) {
    trip <- visits$trip[row]
    on_board[trip] <- on_board[trip] - getting_off[row]
    stop <- visits$stop[row]
    here <- waiting[[stop]]
    if (!visits$board[row] || length(here) == 0L) {
      next
    }
    now <- visits$depart[row]
    campus_at <- visits$campus_at[row]
    # The best bus still to come is always useful, even if it is late.
    useful <- is.finite(campus_at) &
      group$ready[here] <= now &
      (campus_at <= group$target[here] | campus_at <= visits$best_later[row])
    if (!any(useful)) {
      next
    }
    boarding <- here[useful]
    boarding <- boarding[order(group$ready[boarding])]
    room <- max(capacity[trip] - on_board[trip], 0)
    before <- cumsum(group$riders[boarding]) - group$riders[boarding]
    boards <- pmin(pmax(room - before, 0), group$riders[boarding])
    left <- group$riders[boarding] - boards
    left[left < 1e-9] <- 0

    # Split the groups that only partly fit.
    part <- boards > 0 & left > 0
    if (any(part)) {
      old <- boarding[part]
      new <- length(group$riders) + seq_along(old)
      group <- purrr::map(group, \(x) c(x, x[old]))
      group$riders[new] <- left[part]
      group$riders[old] <- boards[part]
    } else {
      new <- integer()
    }
    behind <- c(boarding[boards == 0], new)
    boarding <- boarding[boards > 0]

    if (length(boarding) > 0L) {
      off <- visits$off[row]
      count <- sum(group$riders[boarding])
      on_board[trip] <- on_board[trip] + count
      getting_off[off] <- getting_off[off] + count
      if (visits$then[off] == 0L) {
        group$arrive[boarding] <- visits$done_at[off]
      } else {
        following <- visits$then[off]
        group$ready[boarding] <- visits$arrive[off] + visits$then_walk[off]
        waiting[[following]] <- c(waiting[[following]], boarding)
      }
    }
    if (length(behind) > 0L) {
      first_time <- behind[is.na(group$passed_at[behind])]
      group$passed_at[first_time] <- stop
      group$passed_by[first_time] <- trip
      # Being early no longer matters; being on time does.
      group$target[behind] <- group$class_start[behind]
      if (now + stop_walk[stop] <= visits$best_later[row]) {
        group$arrive[behind] <- now + stop_walk[stop]
        group$walked[behind] <- TRUE
        behind <- integer()
      }
    }
    waiting[[stop]] <- c(
      setdiff(waiting[[stop]], c(boarding, here[useful])),
      behind
    )
    if (length(boarding) > 0L && visits$then[visits$off[row]] == stop) {
      waiting[[stop]] <- c(waiting[[stop]], boarding)
    }
  }
  as.data.frame(group[c(
    "area",
    "class_start",
    "riders",
    "arrive",
    "passed_at",
    "passed_by",
    "walked"
  )])
}

#' List the times when riders want to be on campus
#' @param first_classes Named vector from `count_first_classes()`.
#' @param early Minutes before class that riders aim for, in equal shares.
#' @return A data frame with `class_start`, `target` and `share` (of all
#'   riders).
list_targets <- function(first_classes, early = c(0, 5, 10, 15)) {
  targets <- expand.grid(
    class_start = as.numeric(names(first_classes)),
    early = early
  )
  targets$target <- targets$class_start - targets$early
  targets$share <- rep(
    first_classes / sum(first_classes) / length(early),
    length(early)
  )
  targets[c("class_start", "target", "share")]
}

#' Plan the trips of all riders on one day
#'
#' Riders of all areas have the same class times. Areas without a trip in time
#' for a class have no plan for it.
#'
#' @param day List with `bus_day` from `plan_bus_day()`, `home_walk` (see
#'   `plan_riders()`) and `stop_walk` (see `load_buses()`).
#' @param targets Data frame from `list_targets()`.
#' @param ... Passed to `plan_riders()`.
#' @return A data frame from `plan_riders()` with `class_start` and `share` (of
#'   the riders in the area).
plan_day <- function(day, targets, ...) {
  plans <- plan_riders(day$bus_day, day$home_walk, unique(targets$target), ...)
  merge(plans[is.finite(plans$leave), ], targets, by = "target")
}

#' Get the mean trip time by bus from each home area
#'
#' From the time to leave home to the time that riders want to be on campus.
#'
#' @param plans Data frame from `plan_day()`.
#' @param n_areas Number of home areas.
#' @return Minutes for each area, or `Inf` for areas without a trip.
measure_bus_minutes <- function(plans, n_areas) {
  minutes <- rep(Inf, n_areas)
  means <- split(plans, plans$area) |>
    purrr::map_dbl(\(x) stats::weighted.mean(x$target - x$leave, x$share))
  minutes[as.integer(names(means))] <- means
  minutes
}

#' Summarize one day of loaded buses
#' @param loaded Data frame from `load_buses()`.
#' @return A one-row data frame. `riders` is the number of riders with a bus in
#'   time; the other columns are percentages of them.
summarize_loads <- function(loaded) {
  share <- function(x) 100 * sum(loaded$riders[x]) / sum(loaded$riders)
  data.frame(
    riders = sum(loaded$riders),
    passed_up_pct = share(!is.na(loaded$passed_at)),
    late_pct = share(loaded$arrive > loaded$class_start),
    walked_pct = share(loaded$walked)
  )
}

#' Simulate the trips to class on one day
#' @param day See `plan_day()`.
#' @param plans Data frame from `plan_day()`.
#' @param riders Students in each area who take the bus that day.
#' @param capacity See `load_buses()`.
#' @return A data frame from `load_buses()`.
simulate_day <- function(day, plans, riders, capacity = 60) {
  plans$riders <- riders[plans$area] * plans$share
  plans <- plans[plans$riders > 0, ]
  load_buses(day$bus_day, plans, day$stop_walk, capacity)
}

#' Add extra buses where most riders are passed up
#'
#' Each extra bus follows the trip that passes up the most riders, which doubles
#' the room on that trip.
#'
#' @param day,plans,riders,capacity See `simulate_day()`.
#' @param most Most extra buses to add.
#' @return A data frame with `extra_buses` and `passed_up_pct`.
test_extra_buses <- function(day, plans, riders, capacity = 60, most = 6) {
  trips <- seq_len(max(day$bus_day$visits$trip))
  room <- rep(capacity, length(trips))
  passed_up_pct <- rep(0, most + 1)
  for (extra in seq_along(passed_up_pct)) {
    loaded <- simulate_day(day, plans, riders, room)
    passed_up_pct[extra] <- summarize_loads(loaded)$passed_up_pct
    passed <- tapply(
      loaded$riders,
      factor(loaded$passed_by, levels = trips),
      sum,
      default = 0
    )
    room[which.max(passed)] <- room[which.max(passed)] + capacity
  }
  data.frame(extra_buses = seq(0, most), passed_up_pct = passed_up_pct)
}

#' Let riders leave the bus when it is often full
#'
#' Repeats the day. After each round, areas where more riders are passed up
#' have a longer trip by bus, so more of their students walk or drive.
#'
#' @param day,plans,capacity See `simulate_day()`.
#' @param find_riders Function that takes the minutes to add to the bus trip of
#'   each area and returns the riders in each area.
#' @param penalty Minutes added to the bus trip if every rider is passed up.
#' @param rounds Days to repeat.
#' @return A data frame from `load_buses()` for the last day.
avoid_full_buses <- function(
  day,
  plans,
  capacity,
  find_riders,
  penalty = 30,
  rounds = 12
) {
  areas <- seq_len(nrow(day$home_walk))
  passed_share <- rep(0, length(areas))
  for (round in seq_len(rounds)) {
    riders <- find_riders(penalty * passed_share)
    loaded <- simulate_day(day, plans, riders, capacity)
    area <- factor(loaded$area, levels = areas)
    passed <- tapply(
      loaded$riders * !is.na(loaded$passed_at),
      area,
      sum,
      default = 0
    )
    total <- tapply(loaded$riders, area, sum, default = 0)
    # Riders learn slowly, so that the result settles.
    passed_share <- (passed_share + as.numeric(passed / pmax(total, 1e-9))) / 2
  }
  loaded
}

#' Count buses that go straight to campus
#'
#' @param day See `plan_day()`.
#' @param stop_ids Stops that count as one place. A trip counts once.
#' @param max_ride Longest ride in minutes.
#' @param max_walk Longest walk from the last stop to campus, in minutes.
#' @param hours Hours of the day to count.
#' @return The mean number of buses per hour.
count_direct_buses <- function(
  day,
  stop_ids,
  max_ride = 20,
  max_walk = 10,
  hours = 8:16
) {
  visits <- day$bus_day$visits
  here <- day$bus_day$stops$id[visits$stop] %in% stop_ids & visits$board
  at_campus <- day$stop_walk[visits$stop] <= max_walk & visits$alight
  buses <- merge(
    visits[here, c("trip", "depart")],
    visits[at_campus, c("trip", "arrive")],
    by = "trip"
  )
  ride <- buses$arrive - buses$depart
  buses <- buses[ride > 0 & ride <= max_ride, ]
  first <- tapply(buses$depart, buses$trip, min)
  sum(first %/% 60 %in% hours) / length(hours)
}
