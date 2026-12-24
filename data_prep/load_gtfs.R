#' Convert GTFS clock times to minutes after midnight
#'
#' GTFS hours can pass 24 for trips that run after midnight.
#'
#' @param x Character vector of `H:MM:SS` or `HH:MM:SS` times.
#' @return Numeric vector of minutes.
gtfs_time_to_minutes <- function(x) {
  is_time <- grepl("^[0-9]{1,2}:[0-9]{2}:[0-9]{2}$", x)
  if (!all(is_time)) {
    cli::cli_abort(
      "{sum(!is_time)} GTFS time{?s} {?is/are} blank or malformed."
    )
  }
  parts <- data.table::tstrsplit(x, ":", fixed = TRUE, type.convert = TRUE)
  parts[[1]] * 60 + parts[[2]] + parts[[3]] / 60
}

#' Check that a service date is an ordinary class day
#'
#' @param term Term name, as used in the WWU event files.
#' @param service_date Date to check.
#' @param events_dir Folder with the WWU event files.
#' @return `service_date`, invisibly. Stops if the date is not a Tuesday to
#'   Thursday in session, or is in a holiday or finals period.
check_class_day <- function(term, service_date, events_dir) {
  covers_date <- function(file) {
    ranges <- data.table::fread(file.path(events_dir, file))
    ranges <- ranges[ranges$term == term, ]
    start <- as.Date(ranges$date_start, "%m/%d/%y")
    end <- as.Date(ranges$date_end, "%m/%d/%y")
    any(start <= service_date & service_date <= end)
  }
  problems <- c(
    "is not a Tuesday, Wednesday or Thursday" = !format(service_date, "%u") %in%
      2:4,
    "is not in session" = !covers_date("quarter_ranges.csv"),
    "is a holiday" = covers_date("holiday_schedule.csv"),
    "is in finals week" = covers_date("final_schedule.csv")
  )
  if (any(problems)) {
    cli::cli_abort(
      "{term}: {service_date} {names(problems)[problems]}."
    )
  }
  invisible(service_date)
}

#' Load GTFS feeds into one SQLite database
#'
#' The schema's keys check the feeds: a duplicate ID, or a trip or stop time
#' that points to a missing record, stops the load.
#'
#' @param periods Data frame with `period`, `feed_file`, `service_date` and
#'   `in_session`. Dates marked as in session must be ordinary class days.
#' @param gtfs_dir Folder with the zipped feeds.
#' @param events_dir Folder with the WWU event files.
#' @param db_file SQLite file to create.
#' @param schema_file SQL file that creates the tables.
#' @param overwrite Replace an existing database?
#' @return `db_file`, invisibly.
load_gtfs_feeds <- function(
  periods,
  gtfs_dir,
  events_dir,
  db_file,
  schema_file = "sql/schema.sql",
  overwrite = FALSE
) {
  if (file.exists(db_file) && !overwrite) {
    cli::cli_inform("Keeping existing file {.file {db_file}}.")
    return(invisible(db_file))
  }
  in_session <- periods[periods$in_session, ]
  purrr::walk2(in_session$period, in_session$service_date, \(term, date) {
    check_class_day(term, date, events_dir)
  })

  # Build in a temporary file so a failed load never leaves a partial database.
  temp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(temp_db), add = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), temp_db)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  run_sql_file(con, schema_file)

  DBI::dbAppendTable(
    con,
    "period",
    data.frame(
      period = periods$period,
      feed_file = periods$feed_file,
      service_date = format(periods$service_date, "%Y%m%d"),
      weekday = as.integer(format(periods$service_date, "%u"))
    )
  )
  purrr::walk2(periods$period, periods$feed_file, \(period, feed_file) {
    load_gtfs_feed(con, period, file.path(gtfs_dir, feed_file))
  })

  dir.create(dirname(db_file), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(temp_db, db_file, overwrite = overwrite)) {
    cli::cli_abort("Could not write {.file {db_file}}.")
  }
  invisible(db_file)
}

#' Load one GTFS feed
#' @param con Database connection.
#' @param period Period name to store with each row.
#' @param zip_file Path of the zipped feed.
#' @return `NULL`, invisibly.
load_gtfs_feed <- function(con, period, zip_file) {
  feed_dir <- tempfile("gtfs_")
  on.exit(unlink(feed_dir, recursive = TRUE), add = TRUE)
  utils::unzip(zip_file, exdir = feed_dir)

  # Parents come before children, so that the foreign keys hold.
  tables <- c(
    "routes",
    "stops",
    "calendar",
    "calendar_dates",
    "trips",
    "stop_times"
  )
  purrr::walk(tables, \(table) {
    dat <- data.table::fread(
      file.path(feed_dir, paste0(table, ".txt")),
      colClasses = "character",
      data.table = FALSE
    )
    if (table == "stop_times") {
      dat$arrival_min <- gtfs_time_to_minutes(dat$arrival_time)
      dat$departure_min <- gtfs_time_to_minutes(dat$departure_time)
    }
    dat$period <- period
    DBI::dbAppendTable(con, table, dat[DBI::dbListFields(con, table)])
  })
  invisible(NULL)
}

#' Run every statement in a SQL file
#' @param con Database connection.
#' @param file SQL file. Statements end with a semicolon at the end of a line.
#' @return `NULL`, invisibly.
run_sql_file <- function(con, file) {
  sql <- sub("--.*$", "", readLines(file)) |> paste(collapse = "\n")
  statements <- trimws(strsplit(sql, ";[ ]*(\n|$)")[[1]])
  purrr::walk(statements[nzchar(statements)], \(x) DBI::dbExecute(con, x))
  invisible(NULL)
}
