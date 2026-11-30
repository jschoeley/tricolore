#' Lines of constant share in ternary coordinates
#'
#' `geom_ternary_intercept()` draws reference lines along which one share of
#' a composition is constant, e.g. to mark a centre composition. It is the
#' ternary counterpart of [ggplot2::geom_hline()] and [ggplot2::geom_vline()]
#' and is meant to be used with [coord_ternary()]. Lines always span the
#' visible triangle, also when it is zoomed in with `coord_ternary(limits = )`.
#'
#' @param x,y,z Numeric vectors of shares at which to draw lines of constant
#'   `x`, `y` and `z` share respectively.
#' @param ... Other arguments passed on to [ggplot2::layer()]'s `params`,
#'   usually aesthetics such as `colour`, `linewidth`, `linetype` or `alpha`.
#' @inheritParams ggplot2::geom_hline
#'
#' @return A ggplot2 layer.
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
#'   geom_ternary_intercept(x = 0.5, colour = "red") +
#'   geom_ternary_intercept(x = 0.2, y = 0.3, z = 0.5, linetype = "dashed") +
#'   coord_ternary()
geom_ternary_intercept <- function(
  x = NULL,
  y = NULL,
  z = NULL,
  ...,
  na.rm = FALSE,
  show.legend = NA
) {
  values <- list(x = x, y = y, z = z)
  for (axis in names(values)) {
    value <- values[[axis]]
    if (!is.null(value) && (!is.numeric(value) || anyNA(value))) {
      cli::cli_abort(
        "{.arg {axis}} must be a numeric vector without missing values."
      )
    }
  }
  values <- values[lengths(values) > 0]
  if (length(values) == 0) {
    cli::cli_abort("At least one of {.arg x}, {.arg y} or {.arg z} must be given.")
  }

  data <- data.frame(
    share = rep(names(values), lengths(values)),
    intercept = unlist(values, use.names = FALSE)
  )

  layer(
    data = data,
    mapping = aes(share = .data$share, intercept = .data$intercept),
    stat = "identity",
    geom = GeomTernaryIntercept,
    position = "identity",
    show.legend = show.legend,
    inherit.aes = FALSE,
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_ternary_intercept
#' @format NULL
#' @usage NULL
#' @export
GeomTernaryIntercept <- ggproto(
  "GeomTernaryIntercept",
  Geom,
  required_aes = c("share", "intercept"),
  default_aes = GeomHline$default_aes,
  draw_key = draw_key_path,

  draw_panel = function(
    data,
    panel_params,
    coord,
    lineend = "butt",
    na.rm = FALSE
  ) {
    lower <- panel_params$ternary$lower %||% c(0, 0, 0)
    upper <- 1 - (sum(lower) - lower)
    data <- data[!is.na(data$share), , drop = FALSE]
    segments <- lapply(split(data, data$share), function(d) {
      axis <- d$share[1]
      i <- ternary_index[[axis]]
      keep <- !is.na(d$intercept) &
        d$intercept >= lower[i] - ternary_tol &
        d$intercept <= upper[i] + ternary_tol
      d <- d[keep, , drop = FALSE]
      if (nrow(d) == 0) {
        return(NULL)
      }
      v <- pmin(pmax(d$intercept, lower[i]), upper[i])
      ends <- ternary_gridline_shares(axis, v, lower)
      d$x <- ends$start[, 1]
      d$y <- ends$start[, 2]
      d$xend <- ends$end[, 1]
      d$yend <- ends$end[, 2]
      d
    })
    segments <- do.call(rbind, unname(segments))
    if (is.null(segments) || nrow(segments) == 0) {
      return(zeroGrob())
    }
    segments$share <- segments$intercept <- NULL
    GeomSegment$draw_panel(segments, panel_params, coord, lineend = lineend)
  }
)
