# Positions of a layer of `p` after coord_ternary()'s transform.
ternary_positions <- function(p, layer = 1) {
  built <- ggplot2::ggplot_build(p)
  layout <- built@layout
  layout$coord$transform(built@data[[layer]], layout$panel_params[[1]])
}

# Breaks and labels of the three axes of `p`.
ternary_axes <- function(p) {
  ggplot2::ggplot_build(p)@layout$panel_params[[1]]$ternary$axes
}

# All text labels drawn in a grob tree.
grob_labels <- function(x) {
  if (inherits(x, "text")) {
    return(as.character(x$label))
  }
  children <- c(
    if (inherits(x, "gtable")) x$grobs,
    if (inherits(x, "gTree")) x$children
  )
  unlist(lapply(children, grob_labels))
}

ternary_corners <- data.frame(a = c(1, 0, 0), b = c(0, 1, 0), c = c(0, 0, 1))
