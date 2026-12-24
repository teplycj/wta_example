#' Get weekday service for every stop and period
#' @param db_file SQLite file from `load_gtfs_feeds()`.
#' @param query_file SQL query to run.
#' @return A list of data frames: `service`, with one row per stop and period,
#'   and `stops`, with stop names and locations.
read_stop_service <- function(
  db_file,
  query_file = "sql/stop_service.sql"
) {
  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    db_file,
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  query <- readLines(query_file) |> paste(collapse = "\n")
  list(
    service = DBI::dbGetQuery(con, query),
    stops = DBI::dbGetQuery(
      con,
      "SELECT period, stop_id, stop_name, stop_lat, stop_lon FROM stops"
    )
  )
}

#' Pair closed stops with new stops close by
#'
#' Finds stops that moved. A closed and a new stop are paired when each is the
#' other's nearest, and they are within `max_distance`.
#'
#' @param closed,opened `sf` points with a `stop_id` column.
#' @param max_distance Largest move in metres.
#' @return A data frame with `old_id`, `new_id` and `distance_m`.
match_moved_stops <- function(closed, opened, max_distance = 150) {
  if (nrow(closed) == 0L || nrow(opened) == 0L) {
    return(data.frame(
      old_id = character(),
      new_id = character(),
      distance_m = numeric()
    ))
  }
  distance <- matrix(
    as.numeric(sf::st_distance(closed, opened)),
    nrow = nrow(closed)
  )
  nearest_new <- apply(distance, 1, which.min)
  nearest_old <- apply(distance, 2, which.min)
  rows <- seq_len(nrow(closed))
  pairs <- data.frame(
    old_id = closed$stop_id,
    new_id = opened$stop_id[nearest_new],
    distance_m = distance[cbind(rows, nearest_new)]
  )
  pairs[
    nearest_old[nearest_new] == rows & pairs$distance_m <= max_distance,
  ]
}

#' Compare weekday service at each stop between two periods
#'
#' @param service,stops Data frames from `read_stop_service()`.
#' @param before,after Period names.
#' @param max_move Largest distance in metres for a stop to count as moved.
#' @return An `sf` object in UTM zone 10N, one row per stop. `trips_change`
#'   counts trips that riders can board.
compare_stop_service <- function(
  service,
  stops,
  before,
  after,
  max_move = 150
) {
  metrics <- c(
    "boarding_trips",
    "alighting_trips",
    "boarding_trips_per_hour_7_to_19",
    "first_departure_min",
    "last_departure_min",
    "service_hours",
    "routes"
  )
  pick_period <- function(period) {
    service[service$period == period, c("stop_id", metrics)]
  }
  old <- pick_period(before)
  new <- pick_period(after)

  # Use the latest location of each stop.
  places <- stops[stops$period %in% c(before, after), ]
  places <- places[order(places$period != after), ]
  places <- places[!duplicated(places$stop_id), ] |>
    sf::st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326) |>
    sf::st_transform(32610)

  # A stop is closed only if no bus stops there, even to let riders off.
  closed <- setdiff(old$stop_id, new$stop_id)
  opened <- setdiff(new$stop_id, old$stop_id)
  moved <- match_moved_stops(
    places[places$stop_id %in% closed, ],
    places[places$stop_id %in% opened, ],
    max_move
  )
  is_moved <- match(old$stop_id, moved$old_id)
  old$moved_from_stop_id <- moved$old_id[is_moved]
  old$moved_distance_m <- round(moved$distance_m[is_moved])
  old$stop_id <- dplyr::coalesce(moved$new_id[is_moved], old$stop_id)

  change <- dplyr::full_join(
    old,
    new,
    by = "stop_id",
    suffix = c("_before", "_after"),
    relationship = "one-to-one"
  )
  counts <- grep("ing_trips_|per_hour", names(change), value = TRUE)
  change[counts] <- lapply(change[counts], \(x) dplyr::coalesce(x, 0))
  change <- change[
    change$boarding_trips_before > 0 | change$boarding_trips_after > 0,
  ]
  change$trips_change <- change$boarding_trips_after -
    change$boarding_trips_before
  change$status <- dplyr::case_when(
    change$boarding_trips_after + change$alighting_trips_after == 0 ~
      "lost all trips",
    change$boarding_trips_after == 0 ~ "drop-off only now",
    change$boarding_trips_before + change$alighting_trips_before == 0 ~
      "new stop",
    change$trips_change < 0 ~ "fewer trips",
    change$trips_change > 0 ~ "more trips",
    .default = "no change"
  )

  change <- places[c("stop_id", "stop_name")] |>
    dplyr::inner_join(change, by = "stop_id")
  open_now <- change[change$boarding_trips_after > 0, ]
  nearest <- sf::st_nearest_feature(change, open_now)
  change$nearest_open_stop_m <- round(as.numeric(
    sf::st_distance(change, open_now[nearest, ], by_element = TRUE)
  ))
  change[order(change$trips_change, change$stop_id), ]
}
