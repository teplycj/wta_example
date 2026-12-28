# Requires: data.table, purrr

#' Read the meetings of in-person classes
#'
#' Uses the same classes as `count_class_seats()`.
#'
#' @param class_file CSV from `download_wwu_list()`.
#' @param buildings Data frame with `building`.
#' @return A data frame with one row per meeting: `crn` (class number),
#'   `enrolled`, `start` and `end` (minutes after midnight), and `mon` to `fri`.
read_meetings <- function(class_file, buildings) {
  weekdays <- c("mon", "tue", "wed", "thu", "fri")
  classes <- data.table::fread(class_file, data.table = FALSE)
  in_person <- classes$method == "Face to Face Instruction" &
    classes$campus == "Main Campus" &
    classes$building %in% buildings$building &
    !is.na(classes$begin) &
    classes$enrolled > 0
  classes <- classes[in_person, ]
  # Some sections have two rows for one meeting, such as two rooms.
  classes <- classes[!duplicated(classes[c("crn", "begin", weekdays)]), ]
  to_minutes <- function(x) x %/% 100 * 60 + x %% 100
  data.frame(
    crn = classes$crn,
    enrolled = classes$enrolled,
    start = to_minutes(classes$begin),
    end = to_minutes(classes$end),
    classes[weekdays]
  )
}

#' Give simulated students classes that do not overlap
#'
#' WWU does not publish the schedules of single students. This fills every
#' class with its real number of students. Students with fewer classes are more
#' likely to get the next one. Uses random numbers, so set a seed first.
#'
#' @param meetings Data frame from `read_meetings()`.
#' @param n_students Number of students.
#' @param same_day How much students prefer a class on a day when they already
#'   have one. 0 is no preference.
#' @return A data frame with one row per student and class: `student`, `crn`.
assign_classes <- function(meetings, n_students, same_day = 0) {
  # Times are in 15-minute slots from 7:00 to 22:00 on each of five days.
  per_day <- 60L
  slots <- purrr::map(seq_len(nrow(meetings)), \(row) {
    times <- seq(
      (meetings$start[row] - 420) %/% 15 + 1,
      (meetings$end[row] - 421) %/% 15 + 1
    )
    days <- which(unlist(meetings[row, c("mon", "tue", "wed", "thu", "fri")]))
    as.integer(outer(times, (days - 1) * per_day, `+`))
  }) |>
    split(meetings$crn) |>
    purrr::map(\(x) unique(unlist(x)))
  enrolled <- tapply(meetings$enrolled, meetings$crn, max)[names(slots)]

  busy <- matrix(FALSE, n_students, 5L * per_day)
  on_campus <- matrix(0, n_students, 5L)
  n_classes <- integer(n_students)
  fill_order <- names(slots)[order(-enrolled, stats::runif(length(enrolled)))]
  purrr::map(fill_order, \(crn) {
    times <- slots[[crn]]
    days <- unique((times - 1L) %/% per_day + 1L)
    free <- which(rowSums(busy[, times, drop = FALSE]) == 0)
    chance <- pmax(4 - n_classes[free], 0.05)^2 *
      (1 + same_day * rowSums(on_campus[free, days, drop = FALSE]))
    students <- free[
      sample.int(
        length(free),
        min(enrolled[[crn]], length(free)),
        prob = chance
      )
    ]
    busy[students, times] <<- TRUE
    on_campus[students, days] <<- 1
    n_classes[students] <<- n_classes[students] + 1L
    data.frame(student = students, crn = as.integer(crn))
  }) |>
    purrr::list_rbind()
}

#' Count students by their first class of the day
#' @param meetings Data frame from `read_meetings()`.
#' @param schedules Data frame from `assign_classes()`.
#' @param weekday Column of `meetings`, such as `"wed"`.
#' @return A named vector of students. Names are class starts in minutes after
#'   midnight.
count_first_classes <- function(meetings, schedules, weekday) {
  today <- merge(schedules, meetings[meetings[[weekday]], ], by = "crn")
  first <- table(tapply(today$start, today$student, min))
  stats::setNames(as.numeric(first), names(first))
}

#' Split students between walking, the bus and driving
#'
#' A logit model: a way to travel that takes longer is less likely. Students
#' without a car choose between walking and the bus. Where neither is possible,
#' everyone drives. Walking includes bikes. Students close to campus always
#' walk.
#'
#' @param minutes Matrix with one row per area and the columns `walk`, `bus`
#'   and `drive`. Use `Inf` where a way is not possible.
#' @param students Students on campus that day, by area.
#' @param weights Named vector from `fit_mode_weights()`.
#' @param car_share Share of students with a car.
#' @param per_minute How fast the chance falls with each extra minute.
#' @param always_walk Longest walk, in minutes, for which everyone walks.
#' @return A matrix of students, with the rows and columns of `minutes`.
split_modes <- function(
  minutes,
  students,
  weights,
  car_share = 1,
  per_minute = 0.1,
  always_walk = 10
) {
  appeal <- sweep(exp(-per_minute * minutes), 2, weights, `*`)
  appeal[minutes[, "walk"] <= always_walk, c("bus", "drive")] <- 0
  no_car <- appeal
  no_car[, "drive"] <- 0
  has_choice <- rowSums(no_car) > 0
  no_car[!has_choice, "drive"] <- 1
  with_car <- appeal / rowSums(appeal)
  no_car <- no_car / rowSums(no_car)
  students * (car_share * with_car + (1 - car_share) * no_car)
}

#' Find the weights that give the wanted number of riders and drivers
#' @param minutes,students,... See `split_modes()`.
#' @param riders,drivers Students who take the bus and who drive in one day.
#' @return A named vector with `walk` (always 1), `bus` and `drive`.
fit_mode_weights <- function(minutes, students, riders, drivers, ...) {
  weights <- c(walk = 1, bus = 1, drive = 1)
  wanted <- c(bus = riders, drive = drivers)
  for (step in seq_len(500)) {
    now <- colSums(split_modes(minutes, students, weights, ...))[names(wanted)]
    if (all(abs(now - wanted) < 0.5)) {
      return(weights)
    }
    weights[names(wanted)] <- weights[names(wanted)] * wanted / now
  }
  stop("No weights give ", riders, " riders and ", drivers, " drivers.")
}

#' Estimate the bus riders in each area
#' @param minutes,students,... See `split_modes()`.
#' @param riders Students who take the bus in one day.
#' @param drive_share Share of the students on campus who drive.
#' @return Riders for each area.
estimate_bus_riders <- function(
  minutes,
  students,
  riders,
  drive_share = 0.25,
  ...
) {
  drivers <- drive_share * sum(students)
  weights <- fit_mode_weights(minutes, students, riders, drivers, ...)
  split_modes(minutes, students, weights, ...)[, "bus"]
}
