#' Add plot labels for colleges and methods
#'
#' @param x Data frame with a `college` column and, if wanted, `method`.
#' @param colleges Data frame from `download_colleges()`.
#' @return `x` with ordered factors `college_label` (largest college first) and
#'   `method_label`.
add_plot_labels <- function(x, colleges) {
  college_names <- c(
    wwu = "Western Washington\nUniversity",
    whatcom_cc = "Whatcom Community\nCollege",
    bellingham_tech = "Bellingham Technical\nCollege",
    northwest_indian = "Northwest Indian\nCollege"
  )
  method_names <- c(
    raw = "Raw ACS count, split\nby college size",
    weak = "Weak\ndistance effect",
    medium = "Medium\n(main estimate)",
    strong = "Strong\ndistance effect"
  )
  colleges <- colleges[order(-colleges$mean_headcount), ]
  stopifnot(all(colleges$college %in% names(college_names)))
  x$college_label <- factor(
    x$college,
    levels = colleges$college,
    labels = college_names[colleges$college]
  )
  if ("method" %in% names(x)) {
    x$method_label <- factor(
      x$method,
      levels = names(method_names),
      labels = method_names
    )
    stopifnot(!anyNA(x$method_label))
  }
  x
}

#' Text styles shared by the student allocation figures
#' @return A ggplot2 theme.
theme_allocation <- function() {
  ggplot2::theme(
    plot.title = ggplot2::element_text(size = 16, face = "bold"),
    plot.subtitle = ggplot2::element_text(
      color = "#666666",
      margin = ggplot2::margin(t = 4, b = 10)
    ),
    plot.caption = ggplot2::element_text(
      color = "#666666",
      hjust = 0,
      margin = ggplot2::margin(t = 10)
    ),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = ggplot2::margin(12, 12, 12, 12),
    strip.text = ggplot2::element_text(color = "#191919", size = 11),
    legend.text = ggplot2::element_text(color = "#666666"),
    legend.title = ggplot2::element_text(color = "#191919"),
    legend.position = "top",
    legend.justification = "left"
  )
}

#' Plot the share of each college's students within a distance
#'
#' @param methods `by_college` from `estimate_wwu_students()`.
#' @param colleges Data frame from `download_colleges()`.
#' @return A ggplot with one panel per college and one line per method.
plot_distance_curves <- function(methods, colleges) {
  curves <- split(methods, list(methods$college, methods$method)) |>
    purrr::map(\(x) {
      x <- x[order(x$km), ]
      share <- 100 * cumsum(x$students) / sum(x$students)
      data.frame(
        college = x$college[[1]],
        method = x$method[[1]],
        km = c(0, x$km),
        share = c(0, share)
      )
    }) |>
    purrr::list_rbind() |>
    add_plot_labels(colleges)
  levels(curves$college_label) <- gsub(
    "\n",
    " ",
    levels(curves$college_label)
  )
  levels(curves$method_label) <- gsub("\n", " ", levels(curves$method_label))

  ggplot2::ggplot(
    curves,
    ggplot2::aes(
      x = !!rlang::sym("km"),
      y = !!rlang::sym("share"),
      color = !!rlang::sym("method_label"),
      linetype = !!rlang::sym("method_label")
    )
  ) +
    ggplot2::geom_step(linewidth = 0.8) +
    ggplot2::facet_wrap("college_label", axes = "all") +
    ggplot2::scale_color_manual(
      values = c("#666666", "#84b9f3", "#257de0", "#0f4a96")
    ) +
    ggplot2::scale_linetype_manual(
      values = c("22", "solid", "solid", "solid")
    ) +
    ggplot2::scale_y_continuous(labels = \(x) paste0(x, "%")) +
    ggplot2::coord_cartesian(xlim = c(0, 30), ylim = c(0, 100)) +
    ggplot2::labs(
      title = "How far from each college do its students live?",
      subtitle = paste(
        "Share of each college's students who live within a distance of it.",
        "Higher lines mean closer homes."
      ),
      x = "Straight-line distance from the college (km)",
      y = NULL,
      color = NULL,
      linetype = NULL,
      caption = paste0(
        "The Census does not count students by college. The raw line gives ",
        "every college the same mix of home areas.\n",
        "The three distance effects also use housing, age and living with ",
        "parents. ",
        "Sources: ACS 2020-2024, 2020 Census, IPEDS. ",
        "Model estimates, not counts."
      )
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#ebebeb"),
      panel.spacing = ggplot2::unit(18, "pt"),
      axis.text = ggplot2::element_text(color = "#666666"),
      axis.title = ggplot2::element_text(color = "#666666")
    ) +
    theme_allocation() +
    ggplot2::theme(strip.text = ggplot2::element_text(hjust = 0))
}

#' Map where each college's students live, by method
#'
#' @param methods `by_college` from `estimate_wwu_students()`, for block groups.
#' @param colleges Data frame from `download_colleges()`.
#' @param areas `sf` object of block groups, with `geoid`.
#' @param basemap_file GeoPackage from `download_basemap()`.
#' @return A ggplot with one row per college and one column per method.
map_methods <- function(methods, colleges, areas, basemap_file) {
  breaks <- c(0, 0.5, 1, 2, 4, Inf)
  labels <- c("Under 0.5%", "0.5 to 1%", "1 to 2%", "2 to 4%", "4% or more")

  shares <- methods
  college_total <- stats::ave(
    shares$students,
    shares$college,
    shares$method,
    FUN = sum
  )
  shares$class <- cut(
    100 * shares$students / college_total,
    breaks = breaks,
    labels = labels,
    right = FALSE
  )
  rows <- match(shares$geoid, areas$geoid)
  stopifnot(!anyNA(rows))
  shares <- sf::st_sf(shares, geometry = sf::st_geometry(areas)[rows]) |>
    sf::st_transform(32610) |>
    add_plot_labels(colleges)

  water <- sf::st_read(basemap_file, layer = "water", quiet = TRUE) |>
    sf::st_transform(32610)
  campuses <- colleges |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    sf::st_transform(32610) |>
    add_plot_labels(colleges)
  # Bellingham, Ferndale and the Lummi Reservation: all four colleges.
  box <- data.frame(lon = c(-122.70, -122.38), lat = c(48.69, 48.87)) |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
    sf::st_transform(32610) |>
    sf::st_bbox()

  ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = shares,
      ggplot2::aes(fill = class),
      color = "white",
      linewidth = 0.2,
      show.legend = TRUE
    ) +
    ggplot2::geom_sf(data = water, fill = "#d4d4d4", color = NA) +
    ggplot2::geom_sf(
      data = campuses,
      shape = 21,
      size = 2.6,
      stroke = 0.8,
      fill = "#f47230",
      color = "white"
    ) +
    ggplot2::facet_grid(
      stats::reformulate("method_label", response = "college_label"),
      switch = "y"
    ) +
    ggplot2::scale_fill_manual(
      values = c("#e9f2fc", "#b6d5f8", "#6aabf1", "#2370cd", "#0e3d7e"),
      drop = FALSE
    ) +
    ggplot2::coord_sf(
      xlim = box[c("xmin", "xmax")],
      ylim = box[c("ymin", "ymax")],
      expand = FALSE,
      datum = NA
    ) +
    ggplot2::labs(
      title = "Where do each college's students live?",
      subtitle = paste(
        "Share of each college's students in each Census block group.",
        "The orange dot is the college. Water is gray."
      ),
      fill = NULL,
      caption = paste0(
        "The Census does not count students by college, so the raw column is ",
        "the same for all four. Shares include areas outside the map.\n",
        "The three distance effects also use housing, age and living with ",
        "parents. ",
        "Sources: ACS 2020-2024, 2020 Census, IPEDS. ",
        "Model estimates, not counts."
      )
    ) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      panel.border = ggplot2::element_rect(fill = NA, color = "#c2c2c2"),
      panel.spacing = ggplot2::unit(6, "pt")
    ) +
    theme_allocation() +
    ggplot2::theme(
      strip.text.x = ggplot2::element_text(margin = ggplot2::margin(b = 5)),
      strip.text.y.left = ggplot2::element_text(
        angle = 0,
        hjust = 0,
        margin = ggplot2::margin(r = 8)
      )
    )
}

#' Map WWU students before and after the housing and age corrections
#'
#' @param areas `areas` from `estimate_wwu_students()`.
#' @param colleges Data frame from `download_colleges()`.
#' @param basemap_file GeoPackage from `download_basemap()`.
#' @return A patchwork object: before, after, and the change.
map_correction <- function(areas, colleges, basemap_file) {
  areas <- sf::st_transform(areas, 32610)
  count_labels <- c("Under 50", "50 to 99", "100 to 199", "200 to 399", "400+")
  to_class <- function(x) {
    cut(x, c(-Inf, 50, 100, 200, 400, Inf), count_labels, right = FALSE)
  }
  change_labels <- c(
    "100+ fewer",
    "25 to 99 fewer",
    "Less than 25",
    "25 to 99 more",
    "100+ more"
  )
  areas$before <- to_class(areas$wwu_uncorrected)
  areas$after <- to_class(areas$wwu_students)
  areas$change <- cut(
    areas$wwu_students - areas$wwu_uncorrected,
    c(-Inf, -100, -25, 25, 100, Inf),
    change_labels
  )
  water <- sf::st_read(basemap_file, layer = "water", quiet = TRUE) |>
    sf::st_transform(32610)
  campus <- colleges[colleges$college == "wwu", ] |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    sf::st_transform(32610)
  box <- data.frame(lon = c(-122.53, -122.36), lat = c(48.69, 48.81)) |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
    sf::st_transform(32610) |>
    sf::st_bbox()

  draw_panel <- function(column, colors, subtitle) {
    ggplot2::ggplot() +
      ggplot2::geom_sf(
        data = areas,
        ggplot2::aes(fill = !!rlang::sym(column)),
        color = "white",
        linewidth = 0.2,
        show.legend = TRUE
      ) +
      ggplot2::geom_sf(data = water, fill = "#d4d4d4", color = NA) +
      ggplot2::geom_sf(
        data = campus,
        shape = 21,
        size = 2.6,
        stroke = 0.8,
        fill = "#f47230",
        color = "white"
      ) +
      ggplot2::scale_fill_manual(values = colors, drop = FALSE) +
      ggplot2::coord_sf(
        xlim = box[c("xmin", "xmax")],
        ylim = box[c("ymin", "ymax")],
        expand = FALSE,
        datum = NA
      ) +
      ggplot2::labs(subtitle = subtitle, fill = NULL) +
      ggplot2::theme_void(base_size = 11) +
      ggplot2::theme(
        legend.position = "bottom",
        plot.margin = ggplot2::margin(0, 5, 0, 5),
        legend.text = ggplot2::element_text(color = "#666666"),
        legend.key.size = ggplot2::unit(12, "pt"),
        plot.subtitle = ggplot2::element_text(
          color = "#191919",
          margin = ggplot2::margin(b = 4)
        )
      ) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE))
  }
  blues <- c("#e9f2fc", "#b6d5f8", "#6aabf1", "#2370cd", "#0e3d7e")
  red_blue <- c("#b32a2b", "#f0a3a0", "#efefef", "#84b9f3", "#1b64be")

  patchwork::wrap_plots(
    draw_panel("before", blues, "Before: ACS student counts"),
    draw_panel("after", blues, "After: housing and age data added"),
    draw_panel("change", red_blue, "Change in estimated WWU students"),
    nrow = 1
  ) +
    patchwork::plot_annotation(
      title = "Housing and age data change where WWU students may live",
      subtitle = paste(
        "Estimated WWU students in each block group, medium distance effect.",
        "The orange dot is WWU. Water is gray."
      ),
      caption = paste0(
        "Uses household tenure and age, student ages at each college, and ",
        "living with parents.\n",
        "Sources: ACS 2020-2024, 2020 Census, IPEDS. ",
        "Model estimates, not counts."
      ),
      theme = theme_allocation()
    )
}
