# Breaks and labels for ternary color keys.
#
# type 1: `breaks + 1` evenly spaced breaks labelled as percent shares.
# type 2: breaks at 25, 50 and 75 percent.
# type 3: 10 percent-point grid around `center`, see TernaryCenterGrid().
BreaksAndLabels <- function(type, center = NULL, breaks = NULL) {
  switch(
    type,
    {
      at <- seq(0, 1, length.out = breaks + 1)
      label <- as.character(round(at * 100, 1))
      list(
        breaks = list(p1 = at, p2 = at, p3 = at),
        labels = list(p1 = label, p2 = label, p3 = label)
      )
    },
    {
      at <- c(0.25, 0.5, 0.75)
      label <- c("25", "50", "75")
      list(
        breaks = list(p1 = at, p2 = at, p3 = at),
        labels = list(p1 = label, p2 = label, p3 = label)
      )
    },
    TernaryCenterGrid(center = center, spacing = 10)
  )
}

# Template for ternary color keys.
#
# legend_surface: data frame with columns id, vertex, p1, p2, p3 and rgb.
# limits:         2 by 3 matrix of lower and upper limits for p1, p2 and p3.
# brklab:         breaks and labels as returned by BreaksAndLabels().
# show_center:    mark the center on the key?
# center:         ternary coordinates of the grey-point.
# lwd:            linewidth of the surface polygon outlines, which hide the
#                 seams between neighbouring polygons. 0 draws no outlines.
#
# Returns a ggplot.
BasicKey <- function(legend_surface, limits, brklab, show_center, center, lwd) {
  lower <- unname(limits[1, ])
  if (any(lower > 0)) {
    legend_surface <- TernaryClipPolygons(legend_surface, lower)
  }

  surface <- if (lwd > 0) {
    geom_polygon(
      aes(group = .data$id, fill = .data$rgb, colour = .data$rgb),
      linewidth = lwd
    )
  } else {
    geom_polygon(aes(group = .data$id, fill = .data$rgb), colour = NA)
  }

  center_lines <- if (show_center) {
    geom_ternary_intercept(
      x = center[1],
      y = center[2],
      z = center[3],
      colour = "black",
      alpha = 0.5
    )
  }

  ggplot(
    legend_surface,
    aes(x = .data$p1, y = .data$p2, z = .data$p3)
  ) +
    surface +
    scale_colour_identity(guide = "none") +
    scale_fill_identity(guide = "none") +
    scale_x_continuous(
      breaks = brklab[["breaks"]][["p1"]],
      labels = brklab[["labels"]][["p1"]]
    ) +
    scale_y_continuous(
      breaks = brklab[["breaks"]][["p2"]],
      labels = brklab[["labels"]][["p2"]]
    ) +
    coord_ternary(
      limits = if (any(lower > 0)) lower,
      z_breaks = brklab[["breaks"]][["p3"]],
      z_labels = brklab[["labels"]][["p3"]]
    ) +
    center_lines +
    theme_classic() +
    theme(plot.title.position = "plot")
}

# Ternary balance scheme key. Arguments as in ColorMapTricolore(), plus
# label_as ("pct" or "pct_diff"), show_center and limits (see BasicKey()).
ColorKeyTricolore <- function(
  center,
  breaks,
  h_,
  c_,
  l_,
  contrast,
  spread,
  label_as,
  show_center,
  limits = matrix(0:1, nrow = 2, ncol = 3)
) {
  # don't allow more than 99^2 different colors/regions in the legend
  if (breaks > 99) {
    breaks <- 100
  }

  # ternary vertex coordinates and fill color of each sub-triangle
  C <- TernaryMeshCentroids(breaks)
  V <- TernaryMeshVertices(C)
  rgb <- ColorMapTricolore(
    P = C[, -1],
    center,
    breaks = 100,
    h_,
    c_,
    l_,
    contrast,
    spread
  )[["rgb"]]

  legend_surface <- data.frame(
    V,
    rgb = rep(rgb, 3),
    row.names = NULL,
    check.rows = FALSE,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  brklab <- if (label_as == "pct_diff") {
    BreaksAndLabels(3, center, breaks)
  } else if (breaks <= 10) {
    BreaksAndLabels(1, center, breaks)
  } else {
    BreaksAndLabels(2, center, breaks)
  }

  BasicKey(legend_surface, limits, brklab, show_center, center, lwd = 0.5)
}

# Sextant scheme key. Arguments as in ColorMapSextant(), plus label_as,
# show_center and limits (see BasicKey()).
ColorKeySextant <- function(
  center,
  values,
  label_as,
  show_center,
  limits = matrix(0:1, nrow = 2, ncol = 3)
) {
  V <- TernarySextantVertices(center)
  rgb <- rep(values, c(5, 4, 5, 4, 5, 4))

  legend_surface <- data.frame(
    V,
    rgb = rgb,
    row.names = NULL,
    check.rows = FALSE,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  brklab <- if (label_as == "pct_diff") {
    BreaksAndLabels(3, center)
  } else {
    BreaksAndLabels(2, center)
  }

  BasicKey(legend_surface, limits, brklab, show_center, center, lwd = 0)
}
