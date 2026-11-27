# CIE-Lch mixture of ternary compositions (the ternary balance scheme).
#
# P:        n by 3 matrix of ternary compositions.
# center:   ternary coordinates of the grey-point.
# breaks:   number of breaks in the discrete color scale, an integer > 1.
#           Values above 99 imply no discretization.
# h_:       primary hue of the first ternary element in degrees [0, 360].
# c_:       maximum possible chroma of mixed colors [0, 200].
# l_:       lightness of mixed colors [0, 100].
# contrast: lightness contrast of the color scale [0, 1).
# spread:   spread of the color scale around center > 0.
#
# Returns an n row data frame with the input proportions (p1, p2, p3), the
# parameters of the color mixture (h, c, l) and the hex-srgb codes (rgb).
ColorMapTricolore <- function(P, center, breaks, h_, c_, l_, contrast, spread) {
  # closing (copy of closed, non-transformed input data for output)
  P <- P_notrans <- prop.table(P, margin = 1)

  # discretize to nearest ternary mesh centroid. Don't discretize if
  # breaks > 99 to avoid expensive calculations which don't make much of a
  # difference in output.
  if (breaks < 100) {
    P <- TernaryNearest(P, TernaryMeshCentroids(breaks)[, -1])
  }

  # center and scale
  P <- Pertube(P, 1 / center)
  P <- PowerScale(P, spread)

  # chroma matrix: row proportions scaled by the maximum chroma
  C <- P * c_

  # primary colors start at hue h_ and pick two equidistant points on the
  # color wheel. Input hue in degrees, further calculations in radians.
  phi <- (h_ * 0.0174 + c(0, 2.09, 4.19)) %% 6.28

  # each case (i) and group (j = 1, 2, 3) specific color in complex polar form
  # with hue as angle and chroma as radius
  Z <- matrix(
    complex(argument = phi, modulus = c(t(C))),
    ncol = 3,
    byrow = TRUE
  )

  # adding up the rows gives the CIE-Lab (cartesian) coordinates of the convex
  # color mixture in complex form; convert to polar CIE-Luv coordinates and
  # add lightness
  z <- rowSums(Z)
  M <- cbind(h = (Arg(z) * 57.3) %% 360, c = Mod(z), l = l_)

  # decrease lightness and chroma towards the center of the color scale
  cfactor <- M[, 2] * contrast / c_ + 1 - contrast
  M[, 3] <- cfactor * M[, 3]
  M[, 2] <- cfactor * M[, 2]

  # hex-srgb via the hcl (CIE-Luv) color space, without alpha
  rgb <- grDevices::hcl(h = M[, 1], c = M[, 2], l = M[, 3], alpha = 1, fixup = TRUE)
  rgb <- substr(rgb, 1, 7)

  result <- data.frame(
    P_notrans, M[, 1], M[, 2], M[, 3], rgb,
    row.names = NULL,
    check.rows = FALSE,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  colnames(result) <- c("p1", "p2", "p3", "h", "c", "l", "rgb")
  result
}

# Sextant encoding of ternary compositions.
#
# P:      n by 3 matrix of ternary compositions.
# center: ternary coordinates of the sextant meeting point.
# values: 6 element character vector of rgb codes.
#
# Returns an n row data frame with the input proportions (p1, p2, p3), the
# sextant id (sextant) and the hex-srgb codes (rgb).
ColorMapSextant <- function(P, center, values) {
  P <- prop.table(P, margin = 1)

  sextant <- TernarySurroundingSextant(P, center)
  rgb <- values[sextant]

  result <- data.frame(
    P, sextant, rgb,
    row.names = NULL,
    check.rows = FALSE,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  colnames(result) <- c("p1", "p2", "p3", "sextant", "rgb")
  result
}
