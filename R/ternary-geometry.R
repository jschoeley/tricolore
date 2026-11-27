# Ternary geometry helpers for the color keys.
#
# T(K=k^2):   Equilateral triangle subdivided into K equilateral sub-triangles.
#             Each side of T is divided into k intervals of equal length.
# (p1,p2,p3): Barycentric coordinates wrt. T(K).
# id:         One-dimensional index of sub-triangles in T(K).
#
#                  p2           id index
#                  /\               9
#                 /  \            6 7 8
#                /____\         1 2 3 4 5
#              p1      p3
#
# Reference for the mesh: S. H. Derakhshan and C. V. Deutsch (2009): A Color
# Scale for Ternary Mixtures.

# from nnet::which.is.max()
MaxIndex <- function(x) {
  y <- seq_along(x)[x == max(x)]
  if (length(y) > 1L) sample(y, 1L) else y
}

# Matrix of id and barycentric centroid coordinates of the k^2 sub-triangles
# of a segmented equilateral triangle with k rows.
TernaryMeshCentroids <- function(k) {
  K <- k^2
  id <- 1:K

  g <- floor(sqrt(K - id))
  gsq <- g^2
  c1 <- (((-K + id + g * (g + 2) + 1) %% 2) - 3 * gsq - 3 * id + 3 * K + 1) /
    (6 * k)
  c2 <- -(((-K + gsq + id + 2 * g + 1) %% 2) + 3 * g - 3 * k + 1) / (3 * k)
  c3 <- (((-K + gsq + id + 2 * g + 1) %% 2) + 3 * gsq + 6 * g + 3 * id -
    3 * K + 1) / (6 * k)

  cbind(id = id, p1 = c1, p2 = c2, p3 = c3)
}

# Given the centroid matrix C (columns id, p1, p2, p3) of the k^2
# sub-triangles, return their id, vertex id and barycentric vertex coordinates.
TernaryMeshVertices <- function(C) {
  k <- sqrt(nrow(C))
  j <- k - floor(sqrt(k^2 - C[, 1]))
  i <- C[, 1] - (j - 1) * (2 * k - j + 1)
  term1 <- ((-1)^(i %% 2) * 2) / (3 * k)
  term2 <- ((-1)^(i %% 2)) / (3 * k)

  v1 <- cbind(C[, 2] - term1, C[, 3] + term2, C[, 4] + term2)
  v2 <- cbind(C[, 2] + term2, C[, 3] - term1, C[, 4] + term2)
  v3 <- cbind(C[, 2] + term2, C[, 3] + term2, C[, 4] - term1)

  V <- cbind(C[, 1], rep(1:3, each = nrow(C)), rbind(v1, v2, v3))
  colnames(V) <- c("id", "vertex", "p1", "p2", "p3")
  V
}

# Distances between the ternary coordinate p and the rows of C.
# https://en.wikipedia.org/wiki/Barycentric_coordinate_system#Distance_between_points
TernaryDistance <- function(p, C) {
  Q <- t(p - t(C))
  -Q[, 2] * Q[, 3] - Q[, 3] * Q[, 1] - Q[, 1] * Q[, 2]
}

# For each row of P return the nearest row of C.
TernaryNearest <- function(P, C) {
  id <- apply(P, 1, function(x) MaxIndex(-TernaryDistance(x, C)))
  C[id, ]
}

# Gridlines centered around the composition `center` with `spacing` in
# percent-point increments. Returns list(breaks = , labels = ), each a list
# with elements p1, p2, p3.
TernaryCenterGrid <- function(center, spacing) {
  div_seq <- seq(0, 1, spacing / 100)
  div_seq <- c(-rev(div_seq), div_seq[-1])

  # proportion difference from center, keeping possible values only
  div_seq <- list(
    p1 = div_seq[div_seq >= -center[1] & div_seq <= 1 - center[1]],
    p2 = div_seq[div_seq >= -center[2] & div_seq <= 1 - center[2]],
    p3 = div_seq[div_seq >= -center[3] & div_seq <= 1 - center[3]]
  )

  # percent-point difference from center, center labelled as percent share
  labels <- lapply(div_seq, function(x) formatC(x * 100, flag = "+"))
  center_pct <- paste0(formatC(center * 100, digits = 1, format = "f"), "%")
  labels[["p1"]][labels[["p1"]] == "-0"] <- center_pct[1]
  labels[["p2"]][labels[["p2"]] == "-0"] <- center_pct[2]
  labels[["p3"]][labels[["p3"]] == "-0"] <- center_pct[3]

  breaks <- list(
    p1 = div_seq[["p1"]] + center[1],
    p2 = div_seq[["p2"]] + center[2],
    p3 = div_seq[["p3"]] + center[3]
  )

  list(breaks = breaks, labels = labels)
}

# 2 by 3 matrix of lower and upper limits of the compositions in P.
TernaryLimits <- function(P, na.rm = TRUE) {
  limits <- matrix(
    NA,
    nrow = 2,
    ncol = 3,
    dimnames = list(c("lower", "upper"), c("p1", "p2", "p3"))
  )
  limits[1, ] <- apply(P, 2, min, na.rm = na.rm)
  limits[2, ] <- c(
    1 - (limits[1, 2] + limits[1, 3]),
    1 - (limits[1, 1] + limits[1, 3]),
    1 - (limits[1, 1] + limits[1, 2])
  )
  limits
}

# Index, vertex id and barycentric vertex coordinates of the 6 sextants
# meeting at `center`.
TernarySextantVertices <- function(center) {
  p1 <- c(1, 0, 0)
  p2 <- c(0, 1, 0)
  p3 <- c(0, 0, 1)
  a1 <- c(center[1], 1 - center[1], 0)
  a2 <- c(center[1], 0, 1 - center[1])
  b1 <- c(0, center[2], 1 - center[2])
  b2 <- c(1 - center[2], center[2], 0)
  c1 <- c(1 - center[3], 0, center[3])
  c2 <- c(0, 1 - center[3], center[3])

  cbind(
    id = c(
      rep(1, 5), rep(2, 4),
      rep(3, 5), rep(4, 4),
      rep(5, 5), rep(6, 4)
    ),
    vertex = rep(c(1:5, 1:4), 3),
    matrix(
      c(
        center, c1, p1, b2, center, # 1
        center, b2, a1, center, #     2
        center, a1, p2, c2, center, # 3
        center, c2, b1, center, #     4
        center, b1, p3, a2, center, # 5
        center, a2, c1, center #      6
      ),
      ncol = 3,
      nrow = 27,
      byrow = TRUE,
      dimnames = list(NULL, c("p1", "p2", "p3"))
    )
  )
}

# Id (1 to 6) of the sextant around `center` containing each row of P. NA at
# the center or for NA input.
TernarySurroundingSextant <- function(P, center) {
  is_larger <- t(t(P) > center)
  apply(is_larger, 1, function(x) {
    y <- NA
    if (identical(x, c(TRUE, FALSE, FALSE))) y <- 1
    if (identical(x, c(TRUE, TRUE, FALSE))) y <- 2
    if (identical(x, c(FALSE, TRUE, FALSE))) y <- 3
    if (identical(x, c(FALSE, TRUE, TRUE))) y <- 4
    if (identical(x, c(FALSE, FALSE, TRUE))) y <- 5
    if (identical(x, c(TRUE, FALSE, TRUE))) y <- 6
    y
  })
}

# Clip polygons to the sub-triangle where every share is at or above its
# lower limit (Sutherland-Hodgman against the three half-planes p_i >= l_i).
# `V` is a data frame with columns id, vertex, p1, p2, p3 and optionally
# further columns that are constant within id. Linear interpolation keeps
# clipped vertices on the simplex.
TernaryClipPolygons <- function(V, lower) {
  shares <- c("p1", "p2", "p3")
  P <- as.matrix(V[shares])
  inside <- t(t(P) >= lower - ternary_tol)
  n_vertices <- rowsum(rep(1, nrow(V)), V$id, reorder = FALSE)[, 1]
  n_inside <- rowsum(inside * 1, V$id, reorder = FALSE)
  # all vertices on the inside of all three half-planes
  keep <- rowSums(n_inside == n_vertices) == 3
  # all vertices on the outside of one half-plane
  drop <- rowSums(n_inside == 0) > 0
  boundary <- names(n_vertices)[!keep & !drop]

  id <- as.character(V$id)
  unclipped <- V[id %in% names(n_vertices)[keep], , drop = FALSE]
  clipped <- lapply(boundary, function(b) {
    polygon <- V[id == b, , drop = FALSE]
    P <- ClipPolygon(as.matrix(polygon[shares]), lower)
    if (nrow(P) < 3) {
      return(NULL)
    }
    out <- polygon[rep(1, nrow(P)), , drop = FALSE]
    out[shares] <- P
    out$vertex <- seq_len(nrow(P))
    out
  })
  out <- do.call(rbind, c(list(unclipped), clipped))
  rownames(out) <- NULL
  out
}

ClipPolygon <- function(P, lower) {
  for (i in 1:3) {
    n <- nrow(P)
    if (n == 0) {
      break
    }
    out <- vector("list", 2 * n)
    k <- 0
    for (j in seq_len(n)) {
      a <- P[j, ]
      b <- P[if (j == n) 1 else j + 1, ]
      a_in <- a[i] >= lower[i] - ternary_tol
      b_in <- b[i] >= lower[i] - ternary_tol
      if (a_in) {
        k <- k + 1
        out[[k]] <- a
      }
      if (a_in != b_in) {
        t <- (lower[i] - a[i]) / (b[i] - a[i])
        k <- k + 1
        out[[k]] <- a + t * (b - a)
      }
    }
    P <- if (k == 0) P[0, , drop = FALSE] else do.call(rbind, out[seq_len(k)])
  }
  P
}
