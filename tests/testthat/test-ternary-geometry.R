test_that("TernaryMeshCentroids() works", {
  k <- 7
  C <- TernaryMeshCentroids(k)
  expect_equal(nrow(C), k^2)
  expect_equal(C[, "id"], 1:k^2)
  expect_equal(rowSums(C[, 2:4]), rep(1, k^2))
  expect_equal(
    prop.table(apply(C[, 2:4], 2, GeometricMean)),
    rep(1 / 3, 3),
    ignore_attr = TRUE
  )
})

test_that("TernaryClipPolygons() keeps polygons inside the limits", {
  V <- as.data.frame(TernaryMeshVertices(TernaryMeshCentroids(5)))
  V$rgb <- V$id
  lower <- c(0.15, 0.1, 0.05)
  clipped <- TernaryClipPolygons(V, lower)

  P <- as.matrix(clipped[c("p1", "p2", "p3")])
  expect_true(all(t(P) >= lower - 1e-12))
  expect_equal(rowSums(P), rep(1, nrow(P)))
  # constant columns are carried along
  expect_equal(clipped$rgb, clipped$id)
})

test_that("TernaryClipPolygons() preserves the covered area", {
  # area of a polygon in barycentric coordinates, up to a constant
  area <- function(P) {
    x <- P[, 2] / 2 + P[, 3]
    y <- P[, 2]
    abs(sum(x * c(y[-1], y[1]) - c(x[-1], x[1]) * y)) / 2
  }
  V <- as.data.frame(TernaryMeshVertices(TernaryMeshCentroids(4)))
  lower <- c(0.1, 0.2, 0.3)
  clipped <- TernaryClipPolygons(V, lower)
  total <- sum(vapply(
    split(clipped, clipped$id),
    function(d) area(as.matrix(d[c("p1", "p2", "p3")])),
    numeric(1)
  ))
  # the sub-triangle is scaled by 1 - sum(lower) in each direction
  expect_equal(total, area(diag(3)) * (1 - sum(lower))^2)
})

test_that("TernaryClipPolygons() leaves polygons inside the limits alone", {
  V <- as.data.frame(TernarySextantVertices(rep(1 / 3, 3)))
  expect_identical(TernaryClipPolygons(V, c(0, 0, 0)), V)
})
