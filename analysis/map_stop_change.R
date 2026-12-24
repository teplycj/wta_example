#' Sort trip changes into map classes
#' @param change Change in weekday trips.
#' @param status Stop status from `compare_stop_service()`.
#' @return An ordered factor, from the largest loss to the largest gain.
classify_change <- function(change, status) {
  labels <- c(
    "Lost all trips",
    "30+ fewer",
    "10 to 29 fewer",
    "1 to 9 fewer",
    "No change",
    "1 to 9 more",
    "10 to 29 more",
    "30+ more"
  )
  class <- cut(
    change,
    breaks = c(-Inf, -30, -10, -1, 0, 9, 29, Inf),
    labels = labels[-1]
  ) |>
    as.character()
  class[status == "lost all trips"] <- labels[[1]]
  factor(class, levels = labels)
}

#' Map the change in weekday trips at each stop
#'
#' @param change `sf` object from `compare_stop_service()`.
#' @param basemap_file GeoPackage from `download_basemap()`.
#' @param labels Data frame of map notes: `label`, `lon`, `lat`, `hjust`.
#' @param title,subtitle,caption Text for the figure.
#' @return A patchwork object: the county, and a closer view of Bellingham.
map_stop_change <- function(
  change,
  basemap_file,
  labels,
  title,
  subtitle,
  caption
) {
  change$class <- classify_change(change$trips_change, change$status)
  # Draw unchanged stops first and the largest changes last.
  change <- change[
    order(change$class == "Lost all trips", abs(change$trips_change)),
  ]
  roads <- sf::st_read(basemap_file, layer = "roads", quiet = TRUE) |>
    sf::st_transform(32610)
  water <- sf::st_read(basemap_file, layer = "water", quiet = TRUE) |>
    sf::st_transform(32610)
  notes <- sf::st_as_sf(labels, coords = c("lon", "lat"), crs = 4326) |>
    sf::st_transform(32610)

  to_box <- function(lon, lat) {
    sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326) |>
      sf::st_transform(32610) |>
      sf::st_bbox()
  }
  city_box <- to_box(c(-122.5185, -122.4480), c(48.7065, 48.7560))
  # Leaves out a few Skagit County stops, none of which changed.
  county_box <- to_box(c(-122.80, -122.05), c(48.66, 49.01))

  colors <- c(
    "Lost all trips" = "#8f1d1e",
    "30+ fewer" = "#8f1d1e",
    "10 to 29 fewer" = "#dc3c3d",
    "1 to 9 fewer" = "#f0a3a0",
    "No change" = "#c2c2c2",
    "1 to 9 more" = "#84b9f3",
    "10 to 29 more" = "#257de0",
    "30+ more" = "#0f4a96"
  )
  sizes <- c(2.6, 5, 3.6, 2.4, 1, 2.4, 3.6, 5)
  names(sizes) <- names(colors)
  shapes <- c(4, rep(21, 7))
  names(shapes) <- names(colors)
  used <- levels(change$class)[levels(change$class) %in% change$class]

  draw_panel <- function(box, road_types, scale) {
    ggplot2::ggplot() +
      ggplot2::geom_sf(data = water, fill = "#eaf0f4", color = NA) +
      ggplot2::geom_sf(
        data = roads[roads$MTFCC %in% road_types, ],
        color = "#e2e2e2",
        linewidth = 0.25
      ) +
      ggplot2::geom_sf(
        data = change,
        ggplot2::aes(
          fill = class,
          size = class,
          shape = class,
          color = class == "Lost all trips"
        ),
        stroke = 0.5
      ) +
      ggplot2::scale_fill_manual(values = colors, breaks = used) +
      ggplot2::scale_size_manual(values = sizes * scale, breaks = used) +
      ggplot2::guides(
        fill = ggplot2::guide_legend(
          override.aes = list(
            color = ifelse(used == "Lost all trips", "#8f1d1e", "#ffffff")
          )
        )
      ) +
      ggplot2::scale_shape_manual(values = shapes, breaks = used) +
      ggplot2::scale_color_manual(
        values = c("TRUE" = "#8f1d1e", "FALSE" = "#ffffff"),
        guide = "none"
      ) +
      ggplot2::coord_sf(
        xlim = box[c("xmin", "xmax")],
        ylim = box[c("ymin", "ymax")],
        expand = FALSE,
        datum = NA
      ) +
      ggplot2::labs(
        fill = "Change in weekday trips",
        size = "Change in weekday trips",
        shape = "Change in weekday trips",
        x = NULL,
        y = NULL
      ) +
      ggplot2::theme_void(base_size = 11) +
      ggplot2::theme(
        panel.background = ggplot2::element_rect(fill = "white", color = NA),
        panel.border = ggplot2::element_rect(fill = NA, color = "#c2c2c2"),
        plot.subtitle = ggplot2::element_text(
          color = "#191919",
          margin = ggplot2::margin(b = 4)
        ),
        legend.text = ggplot2::element_text(color = "#666666"),
        legend.title = ggplot2::element_text(color = "#191919")
      )
  }

  county <- draw_panel(county_box, c("S1100", "S1200"), 0.55) +
    ggplot2::geom_rect(
      ggplot2::aes(
        xmin = city_box[["xmin"]],
        xmax = city_box[["xmax"]],
        ymin = city_box[["ymin"]],
        ymax = city_box[["ymax"]]
      ),
      fill = NA,
      color = "#191919",
      linewidth = 0.4
    ) +
    ggplot2::guides(fill = "none", size = "none", shape = "none") +
    ggplot2::labs(subtitle = "Whatcom County (box shows the close-up)")

  city <- draw_panel(city_box, c("S1100", "S1200", "S1400"), 1) +
    ggplot2::geom_sf_label(
      data = notes,
      ggplot2::aes(label = !!notes$label, hjust = !!notes$hjust),
      size = 3,
      lineheight = 0.95,
      color = "#191919",
      fill = "#ffffffe6",
      linewidth = 0
    ) +
    ggplot2::labs(subtitle = "WWU, Fairhaven, Samish Way and downtown")

  patchwork::wrap_plots(
    A = county,
    B = patchwork::guide_area(),
    C = city,
    design = "AC\nBC",
    widths = c(1, 1.35),
    heights = c(1.45, 1)
  ) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title = title,
      subtitle = subtitle,
      caption = caption,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = 16, face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#666666"),
        plot.caption = ggplot2::element_text(color = "#666666", hjust = 0)
      )
    )
}
