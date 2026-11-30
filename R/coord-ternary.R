#' Ternary coordinates
#'
#' @description
#' `coord_ternary()` draws three-part compositions (barycentric coordinates)
#' inside an equilateral triangle. Standard ggplot2 geoms work: points, paths,
#' polygons, text, segments, and also rectangles and tiles, which are drawn as
#' parallelograms.
#'
#' Map the three shares of a composition to `x`, `y` and `z` in the
#' plot-level [ggplot2::aes()]:
#'
#' * `x` is drawn at the bottom-left vertex; its axis runs along the left edge.
#' * `y` is drawn at the top vertex; its axis runs along the right edge.
#' * `z` is drawn at the bottom-right vertex; its axis runs along the bottom
#'   edge.
#'
#' Compositions don't need to be closed: each row is divided by `x + y + z`.
#' If `z` is not mapped, it is taken to be `1 - x - y`. This also applies to
#' `xend`/`yend` and to layers that don't inherit the plot-level `z` mapping.
#'
#' @details
#' ## Breaks, labels and titles
#'
#' Breaks and labels of the `x` and `y` axes come from the usual position
#' scales, e.g. `scale_x_continuous(breaks = , labels = )`. `z` has no scale
#' of its own, so use the `z_breaks` and `z_labels` arguments; by default
#' they follow the `x` scale. Axis titles are set with
#' `labs(x = , y = , z = )`. ggplot2 ignores a `z` title unless `z` is mapped;
#' for two-share data, map it explicitly, e.g. `aes(x = a, y = b, z = 1 - a - b)`.
#'
#' ## Theming
#'
#' The `x` and `y` axes use the standard `axis.text.x`, `axis.ticks.x`,
#' `axis.line.x`, `axis.title.x`, `panel.grid.major.x` theme elements (and
#' their `y` counterparts). The `z` axis uses `tricolore.axis.text.z`,
#' `tricolore.axis.ticks.z`, `tricolore.axis.line.z`, `tricolore.axis.title.z`
#' and `tricolore.panel.grid.major.z`, which inherit from `axis.text`,
#' `axis.ticks`, `axis.line`, `axis.title` and `panel.grid.major`. The
#' triangle is filled with `panel.background` and outlined with
#' `panel.border`.
#'
#' ## Facets
#'
#' Facets work. Because the axes stick out of the triangle, use
#' `facet_wrap(axes = "all")` together with
#' `theme(strip.placement = "outside")` to keep labels from overlapping
#' neighbouring panels and strips.
#'
#' ## Invalid compositions
#'
#' Rows with non-finite or negative shares, or a sum of zero, are removed with
#' a warning.
#'
#' @param limits `NULL` for the full triangle, or a numeric vector of length 3
#'   giving the lower limits of the `x`, `y` and `z` shares. The plot then
#'   zooms into the sub-triangle in which all shares are at or above their
#'   lower limits.
#' @param z_breaks Breaks of the `z` axis: [ggplot2::waiver()] to use the
#'   breaks algorithm of the `x` scale, `NULL` for no breaks, or a numeric
#'   vector.
#' @param z_labels Labels of the `z` axis: [ggplot2::waiver()] to use the
#'   labels of the `x` scale, `NULL` for no labels, a character vector of the
#'   same length as `z_breaks`, or a function that takes breaks and returns
#'   labels.
#' @param clip Should drawing be clipped to the extent of the plot panel? One
#'   of `"off"` (the default, so that vertex labels aren't cut) or `"on"`.
#'
#' @return A `CoordTernary` ggproto object, to be added to a plot.
#'
#' @family ternary
#' @export
#' @examples
#' library(ggplot2)
#'
#' df <- data.frame(a = runif(50), b = runif(50), c = runif(50))
#'
#' ggplot(df, aes(x = a, y = b, z = c)) +
#'   geom_point() +
#'   coord_ternary()
#'
#' # percent labels, a centre point, axis titles
#' ggplot(df, aes(x = a, y = b, z = c)) +
#'   geom_point() +
#'   geom_ternary_intercept(x = 1/3, y = 1/3, z = 1/3, linetype = "dashed") +
#'   scale_x_continuous(labels = scales::label_percent()) +
#'   scale_y_continuous(labels = scales::label_percent()) +
#'   coord_ternary(z_labels = scales::label_percent()) +
#'   labs(x = "A", y = "B", z = "C")
#'
#' # zoom into the region where every share is at least 20%
#' ggplot(df, aes(x = a, y = b, z = c)) +
#'   geom_point() +
#'   coord_ternary(limits = c(0.2, 0.2, 0.2))
coord_ternary <- function(
  limits = NULL,
  z_breaks = waiver(),
  z_labels = waiver(),
  clip = "off"
) {
  check_ternary_limits(limits)
  if (!is_waiver(z_breaks) && !is.null(z_breaks) && !is.numeric(z_breaks)) {
    cli::cli_abort(
      "{.arg z_breaks} must be a numeric vector, {.code NULL} or a waiver."
    )
  }
  clip <- rlang::arg_match0(clip, c("off", "on"))

  ggproto(
    NULL,
    CoordTernary,
    limits = list(x = NULL, y = NULL),
    ternary_limits = limits %||% c(0, 0, 0),
    z_breaks = z_breaks,
    z_labels = z_labels,
    expand = TRUE,
    default = FALSE,
    reverse = "none",
    clip = clip
  )
}

#' @rdname coord_ternary
#' @format NULL
#' @usage NULL
#' @export
CoordTernary <- ggproto(
  "CoordTernary",
  CoordCartesian,

  # The ternary-to-Cartesian map is affine, so straight lines stay straight.
  # Returning FALSE makes rectangles and tiles get drawn as polygons, which
  # come out as the correct parallelograms. distance() returns zero, so
  # coord_munch() never subdivides: interpolating x and y alone would leave a
  # mapped z stale.
  is_linear = function() FALSE,

  distance = function(self, x, y, panel_params) {
    numeric(max(length(x) - 1L, 0L))
  },

  is_free = function() FALSE,

  aspect = function(details) sqrt(3) / 2,

  setup_panel_params = function(self, scale_x, scale_y, params = list()) {
    if (scale_x$is_discrete() || scale_y$is_discrete()) {
      cli::cli_abort(
        "{.fn coord_ternary} requires continuous {.field x} and {.field y}.",
        call = NULL
      )
    }
    panel_params <- ggproto_parent(CoordCartesian, self)$setup_panel_params(
      scale_x,
      scale_y,
      params
    )
    lower <- self$ternary_limits
    upper <- 1 - (sum(lower) - lower)

    x_axis <- ternary_scale_axis(scale_x, lower[1], upper[1])
    y_axis <- ternary_scale_axis(scale_y, lower[2], upper[2])
    z_axis <- ternary_z_axis(
      self$z_breaks,
      self$z_labels,
      scale_x,
      lower[3],
      upper[3]
    )

    panel_params$ternary <- list(
      lower = lower,
      axes = list(x = x_axis, y = y_axis, z = z_axis),
      titles = NULL
    )
    panel_params
  },

  setup_panel_guides = function(self, panel_params, guides, params = list()) {
    panel_params
  },

  train_panel_guides = function(self, panel_params, layers, params = list()) {
    panel_params
  },

  transform = function(self, data, panel_params) {
    lower <- panel_params$ternary$lower
    invalid <- 0L
    if (all(c("x", "y") %in% names(data))) {
      xy <- ternary_project(data$x, data$y, data$z, lower)
      data$x <- xy$x
      data$y <- xy$y
      invalid <- invalid + xy$invalid
    }
    if (all(c("xend", "yend") %in% names(data))) {
      xy <- ternary_project(data$xend, data$yend, data$zend, lower)
      data$xend <- xy$x
      data$yend <- xy$y
      invalid <- invalid + xy$invalid
    }
    if (invalid > 0) {
      cli::cli_warn(
        c(
          "Removed {invalid} row{?s} with invalid compositions.",
          i = "Shares must be finite, non-negative, and sum to more than zero."
        ),
        class = "tricolore_warning_invalid_composition"
      )
    }
    data
  },

  render_bg = function(self, panel_params, theme) {
    tern <- panel_params$ternary
    background <- ternary_polygon_grob(
      calc_element("panel.background", theme),
      fill = TRUE
    )
    gridlines <- lapply(c("x", "y", "z"), function(axis) {
      breaks <- tern$axes[[axis]]$breaks
      inner <- breaks > tern$lower[ternary_index[[axis]]] + ternary_tol &
        breaks < tern$axes[[axis]]$upper - ternary_tol
      ternary_gridline_grob(
        axis,
        breaks[inner],
        tern$lower,
        calc_element(ternary_elements[[axis]]$grid, theme)
      )
    })
    grid::grobTree(background, do.call(grid::gList, gridlines))
  },

  render_fg = function(self, panel_params, theme) {
    tern <- panel_params$ternary
    metrics <- ternary_metrics(tern, theme)
    axes <- lapply(c("x", "y", "z"), function(axis) {
      ternary_axis_grob(axis, tern, theme, metrics)
    })
    titles <- lapply(c("x", "y", "z"), function(axis) {
      ternary_title_grob(axis, tern, theme, metrics)
    })
    border <- ternary_polygon_grob(
      calc_element("panel.border", theme),
      fill = FALSE
    )
    grid::grobTree(
      do.call(grid::gList, axes),
      do.call(grid::gList, titles),
      border
    )
  },

  # The axes are drawn inside the panel by render_fg(). These invisible
  # spacers make the gtable reserve room for the labels and titles that stick
  # out of the panel.
  render_axis_h = function(self, panel_params, theme) {
    metrics <- ternary_metrics(panel_params$ternary, theme)
    list(
      top = ternary_spacer(height = metrics$space$top),
      bottom = ternary_spacer(height = metrics$space$bottom)
    )
  },

  render_axis_v = function(self, panel_params, theme) {
    metrics <- ternary_metrics(panel_params$ternary, theme)
    list(
      left = ternary_spacer(width = metrics$space$left),
      right = ternary_spacer(width = metrics$space$right)
    )
  },

  # Titles are drawn at the triangle vertices by render_fg(), so the usual
  # outer axis titles are removed.
  labels = function(self, labels, panel_params) {
    list(x = list(NULL, NULL), y = list(NULL, NULL))
  }
)

# Geometry -----------------------------------------------------------------

ternary_tol <- sqrt(.Machine$double.eps)

ternary_index <- c(x = 1L, y = 2L, z = 3L)

ternary_elements <- list(
  x = list(
    text = "axis.text.x",
    ticks = "axis.ticks.x",
    length = "axis.ticks.length.x",
    line = "axis.line.x",
    title = "axis.title.x",
    grid = "panel.grid.major.x"
  ),
  y = list(
    text = "axis.text.y",
    ticks = "axis.ticks.y",
    length = "axis.ticks.length.y",
    line = "axis.line.y",
    title = "axis.title.y",
    grid = "panel.grid.major.y"
  ),
  z = list(
    text = "tricolore.axis.text.z",
    ticks = "tricolore.axis.ticks.z",
    length = "axis.ticks.length",
    line = "tricolore.axis.line.z",
    title = "tricolore.axis.title.z",
    grid = "tricolore.panel.grid.major.z"
  )
)

# Direction in which ticks point away from the triangle, as an angle in
# degrees. Ticks continue the gridlines of their share across the edge.
ternary_tick_angle <- c(x = 120, y = 0, z = 240)

# Map shares to panel npc. The x vertex is at (0, 0), the y vertex at
# (0.5, 1) and the z vertex at (1, 0). The panel aspect ratio is sqrt(3)/2,
# so the triangle comes out equilateral.
ternary_npc <- function(P, lower) {
  P <- t((t(P) - lower) / (1 - sum(lower)))
  list(x = P[, 2] * 0.5 + P[, 3], y = P[, 2])
}

# Close (x, y, z), flag invalid rows and project to npc.
ternary_project <- function(x, y, z, lower) {
  upper <- 1 - (sum(lower) - lower)
  x <- squish_inf(x, lower[1], upper[1])
  y <- squish_inf(y, lower[2], upper[2])
  if (is.null(z)) {
    z <- 1 - x - y
  }
  P <- cbind(x, y, z)
  P <- P / rowSums(P)
  ok <- rowSums(!is.finite(P)) == 0
  ok[ok] <- rowSums(P[ok, , drop = FALSE] < -ternary_tol) == 0
  P[ok, ] <- pmax(P[ok, ], 0)
  in_bounds <- ok
  in_bounds[ok] <- rowSums(
    t(t(P[ok, , drop = FALSE]) < lower - ternary_tol)
  ) == 0
  P[!in_bounds, ] <- NA_real_
  xy <- ternary_npc(P, lower)
  xy$invalid <- sum(!ok)
  xy
}

squish_inf <- function(x, lower, upper) {
  x[x == -Inf] <- lower
  x[x == Inf] <- upper
  x
}

# Shares of the start and end points of the gridlines of constant `axis`
# share at `values`. Each gridline starts on the axis edge of its share.
ternary_gridline_shares <- function(axis, values, lower) {
  v <- values
  switch(
    axis,
    x = list(
      start = cbind(v, 1 - v - lower[3], lower[3]),
      end = cbind(v, lower[2], 1 - v - lower[2])
    ),
    y = list(
      start = cbind(lower[1], v, 1 - v - lower[1]),
      end = cbind(1 - v - lower[3], v, lower[3])
    ),
    z = list(
      start = cbind(1 - v - lower[2], lower[2], v),
      end = cbind(lower[1], 1 - v - lower[1], v)
    )
  )
}

# Breaks and labels -------------------------------------------------------

ternary_scale_axis <- function(scale, lower, upper) {
  breaks <- scale$get_breaks(c(lower, upper))
  labels <- if (is.null(breaks)) NULL else scale$get_labels(breaks)
  ternary_axis_spec(breaks, labels, lower, upper)
}

ternary_z_axis <- function(z_breaks, z_labels, scale_x, lower, upper) {
  breaks <- if (is_waiver(z_breaks)) {
    scale_x$get_breaks(c(lower, upper))
  } else {
    z_breaks
  }
  if (is.null(breaks)) {
    return(ternary_axis_spec(NULL, NULL, lower, upper))
  }
  labels <- if (is.null(z_labels)) {
    NULL
  } else if (is.function(z_labels)) {
    z_labels(breaks)
  } else if (!is_waiver(z_labels)) {
    if (length(z_labels) != length(breaks)) {
      cli::cli_abort(
        "{.arg z_labels} must have the same length as the {.field z} breaks."
      )
    }
    z_labels
  } else if (
    is_waiver(z_breaks) || is_waiver(scale_x$labels) ||
      is.function(scale_x$labels)
  ) {
    scale_x$get_labels(breaks)
  } else {
    format(breaks, trim = TRUE, justify = "none")
  }
  ternary_axis_spec(breaks, labels, lower, upper)
}

ternary_axis_spec <- function(breaks, labels, lower, upper) {
  breaks <- breaks %||% numeric()
  keep <- !is.na(breaks) &
    breaks >= lower - ternary_tol &
    breaks <= upper + ternary_tol
  labels <- if (is.null(labels) || length(labels) == 0) {
    NULL
  } else if (is.expression(labels)) {
    labels[keep]
  } else {
    as.character(labels)[keep]
  }
  list(breaks = breaks[keep], labels = labels, lower = lower, upper = upper)
}

# Grobs ----------------------------------------------------------------------

is_element_blank <- function(element) {
  is.null(element) || inherits(element, "element_blank")
}

ternary_polygon_grob <- function(element, fill) {
  if (is_element_blank(element)) {
    return(zeroGrob())
  }
  grid::polygonGrob(
    x = c(0, 0.5, 1),
    y = c(0, 1, 0),
    gp = gg_par(
      col = element$colour,
      fill = if (fill) element$fill else NA,
      lwd = element$linewidth,
      lty = element$linetype
    )
  )
}

ternary_gridline_grob <- function(axis, values, lower, element) {
  if (length(values) == 0 || is_element_blank(element)) {
    return(zeroGrob())
  }
  ends <- ternary_gridline_shares(axis, values, lower)
  start <- ternary_npc(ends$start, lower)
  end <- ternary_npc(ends$end, lower)
  element_grob(
    element,
    x = c(rbind(start$x, end$x)),
    y = c(rbind(start$y, end$y)),
    id.lengths = rep(2L, length(values))
  )
}

ternary_spacer <- function(width = grid::unit(0, "pt"), height = width) {
  grid::rectGrob(
    width = width,
    height = height,
    gp = grid::gpar(col = NA, fill = NA)
  )
}

# Size of a piece of text in a theme element, as grid units.
text_extent <- function(element, labels) {
  zero <- grid::unit(0, "pt")
  if (is_element_blank(element) || length(labels) == 0) {
    return(list(width = zero, height = zero))
  }
  label <- if (is.expression(labels)) {
    labels[which.max(nchar(as.character(labels)))]
  } else {
    labels[which.max(nchar(labels))]
  }
  grob <- grid::textGrob(
    label,
    gp = grid::gpar(
      fontsize = element$size,
      fontfamily = element$family %||% "",
      fontface = element$face %||% "plain",
      lineheight = element$lineheight %||% 0.9
    )
  )
  list(width = grid::grobWidth(grob), height = grid::grobHeight(grob))
}

# Tick lengths, label sizes and the room needed around the panel.
ternary_metrics <- function(tern, theme) {
  axes <- c("x", "y", "z")
  ticks <- lapply(axes, function(axis) {
    length <- calc_element(ternary_elements[[axis]]$length, theme)
    blank <- is_element_blank(calc_element(ternary_elements[[axis]]$ticks, theme))
    if (blank || is.null(length)) grid::unit(0, "pt") else length
  })
  labels <- lapply(axes, function(axis) {
    text_extent(
      calc_element(ternary_elements[[axis]]$text, theme),
      tern$axes[[axis]]$labels
    )
  })
  titles <- lapply(axes, function(axis) {
    text_extent(
      calc_element(ternary_elements[[axis]]$title, theme),
      tern$titles[[axis]]
    )
  })
  names(ticks) <- names(labels) <- names(titles) <- axes
  gap <- grid::unit(2.2, "pt")
  s60 <- sin(pi / 3)
  c60 <- cos(pi / 3)

  # titles sit just past the labels next to their vertex
  offset <- list(
    x = ticks$x + gap + 0.6 * max(labels$x$width, labels$z$width),
    # clear the x label pointing up-left from the top vertex
    y = max(
      s60 * (ticks$x + gap + labels$x$width) + c60 * labels$x$height,
      ticks$y + gap + c60 * labels$y$height
    ) + gap,
    z = ticks$y + gap + 0.6 * max(labels$y$width, labels$z$width)
  )

  space <- list(
    top = max(
      s60 * (ticks$x + gap + labels$x$width) + c60 * labels$x$height,
      offset$y + titles$y$height
    ) + gap,
    bottom = max(
      s60 * (ticks$z + gap + labels$z$width) + c60 * labels$z$height,
      c60 * offset$x + titles$x$height,
      c60 * offset$z + titles$z$height
    ) + gap,
    left = max(
      c60 * (ticks$x + gap + labels$x$width) + s60 * labels$x$height,
      c60 * (ticks$z + gap + labels$z$width) + s60 * labels$z$height,
      s60 * offset$x + titles$x$width
    ) + gap,
    right = max(
      ticks$y + gap + labels$y$width,
      s60 * offset$z + titles$z$width
    ) + gap
  )

  list(ticks = ticks, gap = gap, offset = offset, space = space)
}

ternary_axis_grob <- function(axis, tern, theme, metrics) {
  spec <- tern$axes[[axis]]
  elements <- ternary_elements[[axis]]
  i <- ternary_index[[axis]]

  # axis line along the edge
  edge_values <- c(spec$lower, spec$upper)
  edge <- ternary_npc(
    ternary_gridline_shares(axis, edge_values, tern$lower)$start,
    tern$lower
  )
  line_element <- calc_element(elements$line, theme)
  line <- if (is_element_blank(line_element)) {
    zeroGrob()
  } else {
    element_grob(line_element, x = edge$x, y = edge$y)
  }

  n <- length(spec$breaks)
  if (n == 0) {
    return(line)
  }
  at <- ternary_npc(
    ternary_gridline_shares(axis, spec$breaks, tern$lower)$start,
    tern$lower
  )
  angle <- ternary_tick_angle[[axis]] * pi / 180
  dx <- cos(angle)
  dy <- sin(angle)
  tick_length <- metrics$ticks[[axis]]

  tick_element <- calc_element(elements$ticks, theme)
  ticks <- if (is_element_blank(tick_element)) {
    zeroGrob()
  } else {
    element_grob(
      tick_element,
      x = grid::unit(rep(at$x, each = 2), "npc") +
        rep(c(0, dx), n) * tick_length,
      y = grid::unit(rep(at$y, each = 2), "npc") +
        rep(c(0, dy), n) * tick_length,
      id.lengths = rep(2L, n)
    )
  }

  text_element <- calc_element(elements$text, theme)
  labels <- if (is_element_blank(text_element) || is.null(spec$labels)) {
    zeroGrob()
  } else {
    distance <- tick_length + metrics$gap
    # read the labels outwards, never upside down
    text_angle <- ternary_tick_angle[[axis]]
    hjust <- 0
    if (text_angle > 90 && text_angle <= 270) {
      text_angle <- text_angle - 180
      hjust <- 1
    }
    element_grob(
      text_element,
      label = spec$labels,
      x = grid::unit(at$x, "npc") + dx * distance,
      y = grid::unit(at$y, "npc") + dy * distance,
      hjust = hjust,
      vjust = 0.5,
      angle = text_angle,
      margin_x = FALSE,
      margin_y = FALSE
    )
  }

  grid::grobTree(line, ticks, labels)
}

ternary_title_grob <- function(axis, tern, theme, metrics) {
  title <- tern$titles[[axis]]
  element <- calc_element(ternary_elements[[axis]]$title, theme)
  if (is.null(title) || is_waiver(title) || is_element_blank(element)) {
    return(zeroGrob())
  }
  vertex <- list(x = c(0, 0), y = c(0.5, 1), z = c(1, 0))[[axis]]
  angle <- c(x = 210, y = 90, z = 330)[[axis]] * pi / 180
  distance <- metrics$offset[[axis]]
  element_grob(
    element,
    label = title,
    x = grid::unit(vertex[1], "npc") + cos(angle) * distance,
    y = grid::unit(vertex[2], "npc") + sin(angle) * distance,
    hjust = c(x = 1, y = 0.5, z = 0)[[axis]],
    vjust = c(x = 1, y = 0, z = 1)[[axis]],
    angle = 0,
    margin_x = FALSE,
    margin_y = FALSE
  )
}

# Checks -------------------------------------------------------------------

check_ternary_limits <- function(limits, call = rlang::caller_env()) {
  if (is.null(limits)) {
    return(invisible())
  }
  if (
    !is.numeric(limits) || length(limits) != 3 || anyNA(limits) ||
      any(!is.finite(limits))
  ) {
    cli::cli_abort(
      "{.arg limits} must be {.code NULL} or a numeric vector of length 3.",
      call = call
    )
  }
  if (any(limits < 0) || sum(limits) >= 1) {
    cli::cli_abort(
      c(
        "{.arg limits} must be non-negative and sum to less than 1.",
        x = "The limits sum to {.val {sum(limits)}}."
      ),
      call = call
    )
  }
  invisible()
}
