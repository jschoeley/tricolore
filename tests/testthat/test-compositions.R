test_that("GeometricMean() works", {
  expect_equal(GeometricMean(0:4), exp(mean(log(1:4))))
  expect_equal(GeometricMean(0:4, zero.rm = FALSE), 0)
  expect_equal(GeometricMean(c(NA, 0:4), na.rm = TRUE, zero.rm = FALSE), 0)
  expect_equal(
    GeometricMean(c(NA, 0:4), na.rm = FALSE, zero.rm = FALSE),
    NA_real_
  )
  expect_equal(
    GeometricMean(0:4, na.rm = FALSE, zero.rm = TRUE),
    exp(mean(log(1:4)))
  )
  expect_equal(
    GeometricMean(c(NA, 0:4), na.rm = FALSE, zero.rm = TRUE),
    NA_real_
  )
  expect_equal(GeometricMean(0, zero.rm = TRUE), NaN)
})

test_that("Centre() works", {
  P <- prop.table(matrix(runif(300), 100), margin = 1)
  expect_equal(
    prop.table(apply(t(t(P) / Centre(P)), 2, GeometricMean)),
    rep(1 / 3, 3)
  )
  expect_length(Centre(P), 3)
})

test_that("Pertube() works", {
  P <- prop.table(matrix(runif(300), 100), margin = 1)
  expect_equal(Pertube(P, rep(1 / 3, 3)), P)
  expect_equal(Centre(Pertube(P, 1 / Centre(P))), rep(1 / 3, 3))
  expect_equal(dim(Pertube(P, rep(1 / 3, 3))), c(100, 3))
})
