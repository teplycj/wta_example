# Requires: ggplot2, patchwork, rlang, sf

#' Chart and map the riders that full buses pass up
#'
#' @param results Data frame with `test`, `period`, `riders` and
#'   `passed_up_pct`.
#' @param likely_riders Low and high estimate of the real number of riders.
#' @param passed_stops Data frame with `period`, `lat`, `lon` and `passed_up`.
#' @param areas `sf` object of block groups.
#' @param campus One-row data frame with `lat` and `lon`.
#' @param basemap_file GeoPackage from `download_basemap()`.
#' @param text_theme ggplot2 theme for the title and caption.
#' @return A patchwork object.
plot_bus_capacity <- function(
  results,
  likely_riders,
  passed_stops,
  areas,
  campus,
  basemap_file,
  text_theme
) {
  label_dates <- function(x) {
    factor(
      x,
      levels = c("spring_2026", "fall_2026"),
      labels = c("Before (April 2026)", "After (October 2026)")
    )
  }
  results$date <- label_dates(results$period)
  passed_stops$date <- label_dates(passed_stops$period)

  patchwork::wrap_plots(
    chart_passed_riders(results, likely_riders),
    map_passed_riders(passed_stops, areas, campus, basemap_file),
    ncol = 1,
    heights = c(1, 1.35)
  ) +
    patchwork::plot_annotation(
      title = "Full buses may leave more WWU riders behind after the change",
      subtitle = paste(
        "Simulated Wednesday trips to class with 60 riders per bus, the same",
        "riders on both dates."
      ),
      caption = paste0(
        "Uses scheduled trips only. WTA planned extra shuttles for when route ",
        "190 is full, which would lower the October numbers.\n",
        "The likely range is a rough estimate from what WWU pays WTA. Other ",
        "passengers are not counted.\n",
        "Sources: WTA schedules, WWU class schedule, Census, IPEDS. Streets ",
        "\u00a9 OpenStreetMap contributors. Model estimates, not counts."
      ),
      theme = text_theme
    )
}

#' Chart passed-up riders by the number of riders
#' @param results See `plot_bus_capacity()`, with a `date` factor.
#' @param likely_riders See `plot_bus_capacity()`.
#' @return A ggplot.
chart_passed_riders <- function(results, likely_riders) {
  rooms <- c(main = "60 per bus", room_for_45 = "45 per bus")
  results <- results[results$test %in% names(rooms), ]
  results$room <- factor(results$test, levels = names(rooms), labels = rooms)
  ggplot2::ggplot(
    results,
    ggplot2::aes(
      x = !!rlang::sym("riders"),
      y = !!rlang::sym("passed_up_pct"),
      color = !!rlang::sym("date"),
      linetype = !!rlang::sym("room")
    )
  ) +
    ggplot2::annotate(
      "rect",
      xmin = likely_riders[["low"]],
      xmax = likely_riders[["high"]],
      ymin = -Inf,
      ymax = Inf,
      fill = "#f2f2f2"
    ) +
    ggplot2::annotate(
      "text",
      x = mean(likely_riders),
      y = Inf,
      label = "Likely range",
      vjust = 1.6,
      size = 3.3,
      color = "#666666"
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::scale_color_manual(values = c("#7a7a7a", "#257de0")) +
    ggplot2::scale_linetype_manual(values = c("solid", "22")) +
    ggplot2::scale_x_continuous(
      labels = \(x) format(x, big.mark = ","),
      expand = ggplot2::expansion(c(0, 0.02))
    ) +
    ggplot2::scale_y_continuous(
      labels = \(x) paste0(x, "%"),
      expand = ggplot2::expansion(c(0, 0.03))
    ) +
    ggplot2::labs(
      subtitle = "Share of riders passed up by at least one full bus",
      x = "WWU students who take the bus to campus in one day",
      y = NULL,
      color = NULL,
      linetype = NULL
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#ebebeb"),
      axis.text = ggplot2::element_text(color = "#666666"),
      axis.title = ggplot2::element_text(color = "#666666"),
      legend.position = "top",
      legend.justification = "left",
      legend.text = ggplot2::element_text(color = "#666666"),
      legend.key.width = ggplot2::unit(26, "pt"),
      plot.subtitle = ggplot2::element_text(color = "#191919")
    )
}

#' Map passed-up riders at each stop
#' @param passed_stops,areas,campus,basemap_file See `plot_bus_capacity()`.
#' @return A ggplot with one panel per date.
map_passed_riders <- function(passed_stops, areas, campus, basemap_file) {
  to_points <- function(x) {
    sf::st_as_sf(x, coords = c("lon", "lat"), crs = 4326) |>
      sf::st_transform(32610)
  }
  water <- sf::st_read(basemap_file, layer = "water", quiet = TRUE) |>
    sf::st_transform(32610)
  roads <- sf::st_read(basemap_file, layer = "roads", quiet = TRUE) |>
    sf::st_transform(32610)
  box <- data.frame(lon = c(-122.53, -122.42), lat = c(48.705, 48.785)) |>
    to_points() |>
    sf::st_bbox()
  total <- round(tapply(passed_stops$passed_up, passed_stops$date, sum), -1)
  levels(passed_stops$date) <- paste0(
    names(total),
    ": about ",
    format(total, big.mark = ",", trim = TRUE),
    " passed up"
  )

  ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = sf::st_transform(areas, 32610),
      fill = "#f7f7f7",
      color = NA
    ) +
    ggplot2::geom_sf(data = roads, color = "#dcdcdc", linewidth = 0.2) +
    ggplot2::geom_sf(data = water, fill = "#d4d4d4", color = NA) +
    ggplot2::geom_sf(
      data = to_points(passed_stops[order(-passed_stops$passed_up), ]),
      ggplot2::aes(size = !!rlang::sym("passed_up")),
      shape = 21,
      fill = "#d03b3bb3",
      color = "white"
    ) +
    ggplot2::geom_sf(
      data = to_points(campus),
      shape = 23,
      size = 3,
      fill = "#191919",
      color = "white"
    ) +
    ggplot2::facet_wrap("date") +
    ggplot2::scale_size_area(max_size = 14, breaks = c(10, 50, 150)) +
    ggplot2::coord_sf(
      xlim = box[c("xmin", "xmax")],
      ylim = box[c("ymin", "ymax")],
      expand = FALSE,
      datum = NA
    ) +
    ggplot2::labs(
      subtitle = paste(
        "Stops where riders are first passed up, on a day with 3,000 riders.",
        "The diamond is campus."
      ),
      size = "Riders passed up"
    ) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      panel.border = ggplot2::element_rect(fill = NA, color = "#c2c2c2"),
      panel.spacing = ggplot2::unit(10, "pt"),
      legend.position = "bottom",
      legend.text = ggplot2::element_text(color = "#666666"),
      strip.text = ggplot2::element_text(
        hjust = 0,
        margin = ggplot2::margin(b = 4)
      ),
      plot.subtitle = ggplot2::element_text(
        color = "#191919",
        margin = ggplot2::margin(b = 8)
      )
    )
}

#' Chart how students travel by the length of the walk to campus
#' @param minutes,modes Matrices from the `split_modes()` step: minutes and
#'   students by area, with the columns `walk`, `bus` and `drive`.
#' @param text_theme ggplot2 theme for the title and caption.
#' @return A ggplot.
plot_travel_modes <- function(minutes, modes, text_theme) {
  bands <- cut(
    minutes[, "walk"],
    c(0, 10, 20, 30, 45, 60, Inf),
    labels = c("0-10", "10-20", "20-30", "30-45", "45-60", "Over 60"),
    include.lowest = TRUE
  )
  totals <- rowsum(modes, bands)
  shares <- as.data.frame(as.table(100 * totals / rowSums(totals)))
  names(shares) <- c("band", "mode", "pct")
  shares$band <- factor(
    shares$band,
    levels = rownames(totals),
    labels = paste0(
      rownames(totals),
      "\n",
      format(round(rowSums(totals), -1), big.mark = ",", trim = TRUE)
    )
  )
  shares$mode <- factor(
    shares$mode,
    levels = c("drive", "bus", "walk"),
    labels = c("Drive", "Bus", "Walk or bike")
  )
  ggplot2::ggplot(
    shares,
    ggplot2::aes(
      x = !!rlang::sym("band"),
      y = !!rlang::sym("pct"),
      fill = !!rlang::sym("mode")
    )
  ) +
    ggplot2::geom_col(width = 0.72, color = "white", linewidth = 0.6) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = ifelse(shares$pct >= 6, paste0(round(shares$pct), "%"), "")
      ),
      position = ggplot2::position_stack(vjust = 0.5),
      size = 3.4,
      color = ifelse(shares$mode == "Bus", "white", "#191919")
    ) +
    ggplot2::scale_fill_manual(values = c("#c2c2c2", "#257de0", "#b7d3f6")) +
    ggplot2::scale_y_continuous(
      labels = \(x) paste0(x, "%"),
      expand = ggplot2::expansion(c(0, 0.02))
    ) +
    ggplot2::labs(
      title = "Students 30 to 60 minutes away on foot are most likely to ride",
      subtitle = "Estimated way to campus on a day with 3,000 bus riders",
      x = "Minutes to walk to campus, with the number of students",
      y = NULL,
      fill = NULL,
      caption = paste0(
        "The totals for bus (3,000) and driving (25% of students) are ",
        "assumptions. The model sets where those students live."
      )
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#ebebeb"),
      axis.text = ggplot2::element_text(color = "#666666"),
      axis.title = ggplot2::element_text(color = "#666666"),
      legend.position = "top",
      legend.justification = "left"
    ) +
    text_theme
}
