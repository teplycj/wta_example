# Requires: ggplot2, patchwork, sf

#' Map the change in bus access to campus
#'
#' @param areas `sf` object with `lead_after` and `lead_change`, from
#'   `average_class_starts()`.
#' @param campus One-row data frame with `lat` and `lon`.
#' @param basemap_file GeoPackage from `download_basemap()`.
#' @param text_theme ggplot2 theme for the title and caption.
#' @return A patchwork object.
plot_campus_access <- function(areas, campus, basemap_file, text_theme) {
  patchwork::wrap_plots(
    map_access(
      areas,
      "lead_after",
      breaks = c(0, 20, 30, 45, 60, Inf),
      labels = c("Under 20 min", "20 to 30", "30 to 45", "45 to 60", "60+ min"),
      colors = c("#e9f2fc", "#b6d5f8", "#6aabf1", "#2370cd", "#0e3d7e"),
      title = "Time between leaving home and class, October 2026",
      campus = campus,
      basemap_file = basemap_file
    ),
    map_access(
      areas,
      "lead_change",
      breaks = c(-Inf, -5, -2, 2, 5, Inf),
      labels = c(
        "5+ min shorter",
        "2 to 5 shorter",
        "Within 2 min",
        "2 to 5 longer",
        "5+ min longer"
      ),
      # Shorter is better, so blue comes first.
      colors = c("#1b64be", "#84b9f3", "#efefef", "#f0a3a0", "#b32a2b"),
      title = "Change since April 2026",
      campus = campus,
      basemap_file = basemap_file
    ),
    nrow = 1
  ) +
    patchwork::plot_annotation(
      title = "Most WWU students' trips to class changed little",
      subtitle = paste(
        "Weekday service on October 14 compared with April 15, 2026, for the",
        "same class times. The orange dot is campus."
      ),
      caption = paste0(
        "Average for arrival 0 to 15 minutes before class. Includes waits, ",
        "and walks of up to 30 minutes.\n",
        "Sources: WTA schedules, WWU class schedule, 2020 Census. Streets ",
        "\u00a9 OpenStreetMap contributors."
      ),
      theme = text_theme
    )
}

#' Map one result by block group
#' @param areas,campus,basemap_file See `plot_campus_access()`.
#' @param column Column to map.
#' @param breaks,labels,colors Classes, from low to high.
#' @param title Panel title.
#' @return A ggplot.
map_access <- function(
  areas,
  column,
  breaks,
  labels,
  colors,
  title,
  campus,
  basemap_file
) {
  no_trip <- "No trip"
  class <- cut(areas[[column]], breaks, labels) |> as.character()
  class[is.na(areas$lead_change)] <- no_trip
  areas$class <- factor(class, levels = c(labels, no_trip))
  areas <- sf::st_transform(areas, 32610)
  water <- sf::st_read(basemap_file, layer = "water", quiet = TRUE) |>
    sf::st_transform(32610)
  to_points <- function(x) {
    sf::st_as_sf(x, coords = c("lon", "lat"), crs = 4326) |>
      sf::st_transform(32610)
  }
  box <- data.frame(lon = c(-122.56, -122.36), lat = c(48.685, 48.81)) |>
    to_points() |>
    sf::st_bbox()

  ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = areas,
      ggplot2::aes(fill = class),
      color = "#c2c2c2",
      linewidth = 0.2,
      show.legend = TRUE
    ) +
    ggplot2::geom_sf(data = water, fill = "#d4d4d4", color = NA) +
    ggplot2::geom_sf(
      data = to_points(campus),
      shape = 21,
      size = 2.8,
      stroke = 0.8,
      fill = "#f47230",
      color = "white"
    ) +
    ggplot2::scale_fill_manual(values = c(colors, "white"), drop = FALSE) +
    ggplot2::coord_sf(
      xlim = box[c("xmin", "xmax")],
      ylim = box[c("ymin", "ymax")],
      expand = FALSE,
      datum = NA
    ) +
    ggplot2::labs(subtitle = title, fill = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.text = ggplot2::element_text(color = "#666666"),
      legend.key = ggplot2::element_rect(color = "#c2c2c2"),
      legend.key.size = ggplot2::unit(12, "pt"),
      plot.margin = ggplot2::margin(0, 5, 0, 5),
      plot.subtitle = ggplot2::element_text(
        color = "#191919",
        margin = ggplot2::margin(b = 4)
      )
    )
}
