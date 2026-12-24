# Requires: cli, data.table, dplyr, httr2, purrr, tibble

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Download public WWU class sections for one term
#'
#' Reads WWU's public Browse Classes search. Instructor names and email
#' addresses are deliberately not kept.
#'
#' @param term Six-digit term code, e.g. `"202640"` for Fall 2026.
#' @param page_size Sections per request (the site accepted 500).
#' @param pause Seconds to wait between requests.
#' @return A tibble with one row per section meeting. Sections without a
#'   meeting have one row with missing meeting fields.
#' @export
#' @examples
#' \dontrun{
#' fall <- fetch_wwu_classes("202640") # Fall 2026
#' spring <- fetch_wwu_classes("202620") # Spring 2026
#' }
fetch_wwu_classes <- function(term, page_size = 500L, pause = 1) {
  stopifnot(
    is.character(term),
    length(term) == 1L,
    grepl("^[0-9]{6}$", term),
    page_size >= 1,
    pause >= 0
  )
  base <- "https://registration.banner.wwu.edu/StudentRegistrationSsb/ssb"
  cookies <- tempfile()
  on.exit(unlink(cookies), add = TRUE)

  request <- function(path) {
    httr2::request(base) |>
      httr2::req_url_path_append(path) |>
      httr2::req_cookie_preserve(cookies) |>
      httr2::req_retry(max_tries = 3)
  }

  # The site returns results only after a term is chosen in the session.
  request("term/termSelection") |>
    httr2::req_url_query(mode = "search") |>
    httr2::req_perform()
  request("term/search") |>
    httr2::req_url_query(mode = "search") |>
    httr2::req_body_form(
      term = term,
      studyPath = "",
      studyPathText = "",
      startDatepicker = "",
      endDatepicker = ""
    ) |>
    httr2::req_perform()

  sections <- list()
  repeat {
    page <- request("searchResults/searchResults") |>
      httr2::req_url_query(
        txt_term = term,
        pageOffset = length(sections),
        pageMaxSize = page_size,
        sortColumn = "subjectDescription",
        sortDirection = "asc"
      ) |>
      httr2::req_perform() |>
      httr2::resp_body_json()

    if (!isTRUE(page$success)) {
      stop("The class search failed.", call. = FALSE)
    }
    sections <- c(sections, page$data)
    if (length(page$data) == 0L || length(sections) >= page$totalCount) {
      break
    }
    Sys.sleep(pause)
  }

  if (length(sections) != page$totalCount) {
    stop(
      "Expected ",
      page$totalCount,
      " sections but got ",
      length(sections),
      ".",
      call. = FALSE
    )
  }
  parse_wwu_sections(sections)
}

#' Flatten class sections into one row per meeting
#' @param sections List of sections from the class search.
#' @return A tibble.
#' @keywords internal
parse_wwu_sections <- function(sections) {
  purrr::map(sections, function(s) {
    meetings <- s$meetingsFaculty
    if (length(meetings) == 0L) {
      meetings <- list(list(meetingTime = list()))
    }
    purrr::map(meetings, function(m) {
      t <- m$meetingTime
      tibble::tibble(
        term = s$term,
        crn = s$courseReferenceNumber,
        course = s$subjectCourse,
        title = s$courseTitle %||% NA_character_,
        type = s$scheduleTypeDescription %||% NA_character_,
        method = s$instructionalMethodDescription %||% NA_character_,
        campus = s$campusDescription %||% NA_character_,
        enrolled = s$enrollment %||% NA_integer_,
        capacity = s$maximumEnrollment %||% NA_integer_,
        building = t$building %||% NA_character_,
        building_name = t$buildingDescription %||% NA_character_,
        room = t$room %||% NA_character_,
        begin = t$beginTime %||% NA_character_,
        end = t$endTime %||% NA_character_,
        start_date = t$startDate %||% NA_character_,
        end_date = t$endDate %||% NA_character_,
        mon = t$monday %||% NA,
        tue = t$tuesday %||% NA,
        wed = t$wednesday %||% NA,
        thu = t$thursday %||% NA,
        fri = t$friday %||% NA,
        sat = t$saturday %||% NA,
        sun = t$sunday %||% NA
      )
    }) |>
      dplyr::bind_rows()
  }) |>
    dplyr::bind_rows()
}

#' Download and save WWU class sections for several terms
#'
#' Writes one CSV per term. Existing files are kept unless `overwrite` is
#' `TRUE`, because enrollment can change between downloads.
#'
#' @param term_list Named list of six-digit term codes. Names become file names.
#' @param output_dir Folder for the output files. Created if missing.
#' @param overwrite Replace existing files?
#' @return The output file paths, invisibly.
download_wwu_list <- function(term_list, output_dir, overwrite = FALSE) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  files <- file.path(output_dir, paste0(names(term_list), ".csv"))

  cli::cli_progress_bar(
    "Downloading class list",
    total = length(term_list),
    clear = TRUE
  )
  for (i in seq_along(term_list)) {
    if (file.exists(files[[i]]) && !overwrite) {
      cli::cli_inform("Keeping existing file {.file {files[[i]]}}.")
    } else {
      dat <- fetch_wwu_classes(term_list[[i]])
      data.table::fwrite(x = dat, file = files[[i]])
    }
    cli::cli_progress_update()
  }
  invisible(files)
}
