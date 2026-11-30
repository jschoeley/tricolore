test_that("lines of constant share span the triangle", {
  p <- ggplot2::ggplot() +
    geom_ternary_intercept(x = 0.5, y = 0.25) +
    coord_ternary()
  grob <- ggplot2::layer_grob(p)[[1]]
  expect_equal(as.numeric(grob$x), c(0.25, 0.5, 0.25 / 2 + 0.75, 0.25 / 2))
  expect_equal(as.numeric(grob$y), c(0.5, 0, 0.25, 0.25))
})

test_that("lines respect zoom limits and drop out-of-bounds intercepts", {
  p <- ggplot2::ggplot() +
    geom_ternary_intercept(x = 0.05, z = 0.45) +
    coord_ternary(limits = c(0.1, 0.1, 0.1))
  expect_no_warning(grob <- ggplot2::layer_grob(p)[[1]])
  # x = 0.05 is outside limits and dropped; z = 0.45 is halfway between 0.1 and 0.8
  expect_equal(as.numeric(grob$x), c(0.5, 0.75))
  expect_equal(as.numeric(grob$y), c(0, 0.5))

  p_empty <- ggplot2::ggplot() +
    geom_ternary_intercept(x = 0.05, y = 0.95) +
    coord_ternary(limits = c(0.1, 0.1, 0.1))
  expect_no_warning(grob_empty <- ggplot2::layer_grob(p_empty)[[1]])
  expect_s3_class(grob_empty, "zeroGrob")
})

test_that("geom_ternary_intercept() checks its arguments", {
  expect_snapshot(error = TRUE, geom_ternary_intercept())
  expect_snapshot(error = TRUE, geom_ternary_intercept(x = "a"))
})
