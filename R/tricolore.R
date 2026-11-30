#' Ternary balance color scale
#'
#' Color-code three-part compositions with a ternary balance color scale and
#' return a color key.
#'
#' @param df Data frame of compositional data.
#' @param p1,p2,p3 Column names of the variables in `df` giving the first,
#'   second and third proportion of the ternary composition (strings).
#' @param center Ternary coordinates of the color scale center
#'   (default `c(1/3, 1/3, 1/3)`). `NA` puts the center over the
#'   compositional mean of the data.
#' @param breaks Number of per-axis breaks in the discrete color scale. An
#'   integer > 1. Values above 99 imply no discretization.
#' @param hue Primary hue of the first ternary element (0 to 1).
#' @param chroma Maximum possible chroma of mixed colors (0 to 1).
#' @param lightness Lightness of mixed colors (0 to 1).
#' @param contrast Lightness contrast of the color scale (0 to 1).
#' @param spread Spread of the color scale. Choose values > 1 to focus the
#'   color scale on the center.
#' @param legend Should a legend be returned along with the colors?
#' @param show_data Should the data be shown on the legend?
#' @param show_center Should the center be shown on the legend? By default
#'   `FALSE` if `center` is `c(1/3, 1/3, 1/3)`, otherwise `TRUE`.
#' @param label_as `"pct"` for percent-share labels or `"pct_diff"` for
#'   percent-point-difference from center labels. By default `"pct"` if
#'   `center` is `c(1/3, 1/3, 1/3)`, otherwise `"pct_diff"`.
#' @param crop Should the legend be cropped to the data?
#' @param input_validation Should the function arguments be validated?
#'
#' @return
#' * `legend = FALSE`: a character vector of hex-srgb codes of the ternary
#'   balance scheme colors.
#' * `legend = TRUE`: a list with elements `rgb`, the vector of colors, and
#'   `key`, the color key as a ggplot drawn with [coord_ternary()]. The key
#'   can be modified like any ggplot, e.g. with `labs(x = , y = , z = )` or
#'   [ggplot2::theme()].
#'
#' @family color scales
#' @export
#' @examples
#' P <- as.data.frame(prop.table(matrix(runif(3^6), ncol = 3), 1))
#' tric <- Tricolore(P, "V1", "V2", "V3")
#' head(tric$rgb)
#' tric$key
#'
#' # customize the key
#' tric$key + ggplot2::labs(x = "Share 1", y = "Share 2", z = "Share 3")
Tricolore <- function(
  df,
  p1,
  p2,
  p3,
  center = rep(1 / 3, 3),
  breaks = ifelse(identical(center, rep(1 / 3, 3)), 4, Inf),
  hue = 0.2,
  chroma = 0.7,
  lightness = 0.8,
  contrast = 0.4,
  spread = 1,
  legend = TRUE,
  show_data = TRUE,
  show_center = ifelse(identical(center, rep(1 / 3, 3)), FALSE, TRUE),
  label_as = ifelse(identical(center, rep(1 / 3, 3)), "pct", "pct_diff"),
  crop = FALSE,
  input_validation = TRUE
) {
  if (input_validation) {
    ValidateMainArguments(df, p1, p2, p3)
    ValidateParametersTricolore(
      list(
        breaks = breaks,
        hue = hue,
        chroma = chroma,
        lightness = lightness,
        contrast = contrast,
        center = center,
        spread = spread,
        legend = legend,
        show_data = show_data,
        show_center = show_center,
        label_as = label_as,
        crop = crop
      )
    )
  }

  P <- ClosedComposition(df, p1, p2, p3)

  # center color-scale over data's centre if center == NA
  if (is.na(center[1])) {
    center <- Centre(P)
  }

  # the magic numbers rescale the [0, 1] color specification to the
  # cylindrical-coordinates format required by ColorMapTricolore()
  mixture <- ColorMapTricolore(
    P,
    center,
    breaks,
    hue * 360,
    chroma * 200,
    lightness * 100,
    contrast,
    spread
  )

  if (!legend) {
    return(mixture[["rgb"]])
  }

  key <- ColorKeyTricolore(
    center,
    breaks,
    hue * 360,
    chroma * 200,
    lightness * 100,
    contrast,
    spread,
    label_as,
    show_center,
    KeyLimits(P, crop)
  )

  list(rgb = mixture[["rgb"]], key = FinishKey(key, mixture, p1, p2, p3, show_data))
}

#' Ternary sextant color scale
#'
#' Color-code three-part compositions with a ternary sextant color scale and
#' return a color key.
#'
#' @inheritParams Tricolore
#' @param values 6 element character vector of rgb codes.
#' @param show_center Should the center be shown on the legend?
#'
#' @return
#' * `legend = FALSE`: a character vector of hex-srgb codes of the sextant
#'   scheme colors.
#' * `legend = TRUE`: a list with elements `rgb`, the vector of colors, and
#'   `key`, the color key as a ggplot drawn with [coord_ternary()].
#'
#' @family color scales
#' @export
#' @examples
#' P <- as.data.frame(prop.table(matrix(runif(3^6), ncol = 3), 1))
#' tric <- TricoloreSextant(P, "V1", "V2", "V3")
#' head(tric$rgb)
#' tric$key
TricoloreSextant <- function(
  df,
  p1,
  p2,
  p3,
  center = rep(1 / 3, 3),
  values = c(
    "#FFFF00", "#B3DCC3", "#01A0C6",
    "#B8B3D8", "#F11D8C", "#FFB3B3"
  ),
  legend = TRUE,
  show_data = TRUE,
  show_center = TRUE,
  label_as = ifelse(identical(center, rep(1 / 3, 3)), "pct", "pct_diff"),
  crop = FALSE,
  input_validation = TRUE
) {
  if (input_validation) {
    ValidateMainArguments(df, p1, p2, p3)
    ValidateParametersTricoloreSextant(
      list(
        values = values,
        center = center,
        legend = legend,
        show_data = show_data,
        show_center = show_center,
        label_as = label_as,
        crop = crop
      )
    )
  }

  P <- ClosedComposition(df, p1, p2, p3)

  if (is.na(center[1])) {
    center <- Centre(P)
  }

  mixture <- ColorMapSextant(P, center, values)

  if (!legend) {
    return(mixture[["rgb"]])
  }

  key <- ColorKeySextant(center, values, label_as, show_center, KeyLimits(P, crop))

  list(rgb = mixture[["rgb"]], key = FinishKey(key, mixture, p1, p2, p3, show_data))
}

# 3 column matrix of closed proportions.
ClosedComposition <- function(df, p1, p2, p3) {
  prop.table(cbind(df[[p1]], df[[p2]], df[[p3]]), 1)
}

# Limits of the key: cropped to the data range or the full triangle.
KeyLimits <- function(P, crop) {
  if (crop) {
    TernaryLimits(P, na.rm = TRUE)
  } else {
    matrix(0:1, nrow = 2, ncol = 3)
  }
}

# Axis titles from the input variables and, optionally, the data as points.
FinishKey <- function(key, mixture, p1, p2, p3, show_data) {
  key <- key + labs(x = p1, y = p2, z = p3)
  if (show_data) {
    key <- key +
      geom_point(
        data = mixture[stats::complete.cases(mixture[c("p1", "p2", "p3")]), ],
        colour = "black",
        shape = 16,
        size = 0.5,
        alpha = 0.5
      )
  }
  key
}
