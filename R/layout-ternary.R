# Axis titles for coord_ternary()
#
# Coord$labels() only gets the x and y titles, and only after the panels have
# been drawn. coord_ternary() draws all three titles at the triangle vertices
# from inside the panel, so it needs them earlier, including `labs(z = )`.
#
# LayoutTernary is a thin subclass of the exported ggplot2::Layout. Right
# before rendering, it resolves the x, y and z titles and stores them in the
# panel parameters. Adding coord_ternary() to a plot installs it, through an
# update_ggplot() method. If the hook is missing (e.g. because another
# extension set its own layout), only the titles are lost.

LayoutTernary <- ggproto(
  "LayoutTernary",
  Layout,
  finish_data = function(self, data) {
    data <- ggproto_parent(Layout, self)$finish_data(data)
    if (inherits(self$coord, "CoordTernary")) {
      data <- lapply(data, prepare_ternary_layer_data)
    }
    data
  },
  render = function(self, panels, data, theme, labels) {
    if (inherits(self$coord, "CoordTernary")) {
      titles <- list(
        x = self$resolve_label(self$panel_scales_x[[1]], labels)[["primary"]],
        y = self$resolve_label(self$panel_scales_y[[1]], labels)[["primary"]],
        z = labels[["z"]]
      )
      self$panel_params <- lapply(self$panel_params, function(params) {
        params$ternary$titles <- titles
        params
      })
    }
    ggproto_parent(Layout, self)$render(panels, data, theme, labels)
  }
)

# GeomRect (and GeomTile) and GeomSegment expand their bounds/endpoints into
# x and y rows inside draw_panel() while duplicating any mapped z column across
# all corners/endpoints. Close center/start coordinates and drop z beforehand so
# each corner/endpoint derives z = 1 - x - y on the simplex.
prepare_ternary_layer_data <- function(d) {
  if (nrow(d) == 0) {
    return(d)
  }
  if (all(c("xmin", "xmax", "ymin", "ymax") %in% names(d))) {
    if (
      all(c("x", "y", "z") %in% names(d)) &&
        isTRUE(all.equal((d$xmin + d$xmax) / 2, d$x)) &&
        isTRUE(all.equal((d$ymin + d$ymax) / 2, d$y))
    ) {
      half_w <- (d$xmax - d$xmin) / 2
      half_h <- (d$ymax - d$ymin) / 2
      xy <- close_ternary_xy(d$x, d$y, d$z)
      d$x <- xy$x
      d$y <- xy$y
      d$xmin <- d$x - half_w
      d$xmax <- d$x + half_w
      d$ymin <- d$y - half_h
      d$ymax <- d$y + half_h
    }
    d$z <- NULL
  }
  if (all(c("x", "y", "xend", "yend") %in% names(d))) {
    if ("z" %in% names(d)) {
      xy <- close_ternary_xy(d$x, d$y, d$z)
      d$x <- xy$x
      d$y <- xy$y
      d$z <- NULL
    }
    if ("zend" %in% names(d)) {
      xy <- close_ternary_xy(d$xend, d$yend, d$zend)
      d$xend <- xy$x
      d$yend <- xy$y
      d$zend <- NULL
    }
  }
  d
}

close_ternary_xy <- function(x, y, z) {
  s <- x + y + z
  bad <- !is.finite(s) | s <= 0 |
    x < -ternary_tol | y < -ternary_tol | z < -ternary_tol
  s[bad] <- NA_real_
  list(x = x / s, y = y / s)
}

update_ggplot_external <- S7::new_external_generic(
  "ggplot2",
  "update_ggplot",
  c("object", "plot")
)

S7::method(
  update_ggplot_external,
  list(S7::new_S3_class("CoordTernary"), ggplot2::class_ggplot)
) <- function(object, plot, ...) {
  if (!isTRUE(plot@coordinates$default)) {
    cli::cli_inform(c(
      "Coordinate system already present.",
      i = "Adding new coordinate system, which will replace the existing one."
    ))
  }
  layout <- plot@layout
  is_default <- is.null(layout) || identical(class(layout)[1], "Layout")
  if (is_default || inherits(layout, "LayoutTernary")) {
    layout <- LayoutTernary
  } else {
    cli::cli_inform(c(
      "The plot uses a custom {.cls Layout}.",
      i = "{.fn coord_ternary} can't draw axis titles with it."
    ))
  }
  S7::set_props(plot, coordinates = object, layout = layout)
}
