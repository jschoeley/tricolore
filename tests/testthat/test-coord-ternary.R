test_that("vertices land on the triangle corners", {
  p <- ggplot2::ggplot(ternary_corners, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    coord_ternary()
  out <- ternary_positions(p)
  expect_equal(out$x, c(0, 0.5, 1))
  expect_equal(out$y, c(0, 1, 0))
})

test_that("compositions are closed and z defaults to 1 - x - y", {
  df <- data.frame(a = c(0.2, 0.5), b = c(0.3, 0.1), c = c(0.5, 0.4))
  base <- ggplot2::ggplot(df, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    coord_ternary()
  scaled <- ggplot2::ggplot(df * 10, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    coord_ternary()
  implicit <- ggplot2::ggplot(df, ggplot2::aes(a, b)) +
    ggplot2::geom_point() +
    coord_ternary()

  expected <- ternary_positions(base)[c("x", "y")]
  expect_equal(ternary_positions(scaled)[c("x", "y")], expected)
  expect_equal(ternary_positions(implicit)[c("x", "y")], expected)
  expect_equal(expected$x, c(0.3 / 2 + 0.5, 0.1 / 2 + 0.4))
  expect_equal(expected$y, c(0.3, 0.1))
})

test_that("limits zoom into the sub-triangle", {
  df <- data.frame(
    a = c(0.6, 0.2, 0.2),
    b = c(0.2, 0.6, 0.2),
    c = c(0.2, 0.2, 0.6)
  )
  p <- ggplot2::ggplot(df, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    coord_ternary(limits = c(0.2, 0.2, 0.2))
  out <- ternary_positions(p)
  expect_equal(out$x, c(0, 0.5, 1))
  expect_equal(out$y, c(0, 1, 0))
})

test_that("invalid compositions are removed with a warning", {
  df <- data.frame(
    a = c(0.2, 0, 0.1, 0.3),
    b = c(0.3, 0, 0.5, 0.3),
    c = c(0.5, 0, -0.1, Inf)
  )
  p <- ggplot2::ggplot(df, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    coord_ternary()
  expect_snapshot(out <- ternary_positions(p))
  expect_equal(is.na(out$x), c(FALSE, TRUE, TRUE, TRUE))
})

test_that("breaks and labels come from the x and y scales and z arguments", {
  p <- ggplot2::ggplot(ternary_corners, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_continuous(breaks = c(0.1, 0.9), labels = c("lo", "hi"))
  axes <- ternary_axes(p + coord_ternary(z_breaks = 0.5, z_labels = "half"))
  expect_equal(axes$x$breaks, c(0.1, 0.9))
  expect_equal(axes$x$labels, c("lo", "hi"))
  expect_equal(axes$y$breaks, c(0, 0.25, 0.5, 0.75, 1))
  expect_equal(axes$z$labels, "half")

  axes <- ternary_axes(p + coord_ternary(limits = c(0.2, 0, 0)))
  expect_equal(axes$x$breaks, 0.9)
  expect_equal(axes$x$labels, "hi")
})

test_that("axis titles are taken from labs(), including z", {
  p <- ggplot2::ggplot(ternary_corners, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    coord_ternary()
  expect_s3_class(p@layout, "LayoutTernary")
  expect_contains(grob_labels(ggplot2::ggplotGrob(p)), c("a", "b", "c"))

  p <- p + ggplot2::labs(x = "First", y = "Second", z = "Third")
  labels <- grob_labels(ggplot2::ggplotGrob(p))
  expect_contains(labels, c("First", "Second", "Third"))
  expect_disjoint(labels, c("a", "b", "c"))
})

test_that("ternary plots work with facets and inside other plots", {
  df <- rbind(ternary_corners, ternary_corners)
  df$g <- rep(c("one", "two"), each = 3)
  p <- ggplot2::ggplot(df, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point() +
    ggplot2::facet_wrap(ggplot2::vars(g), axes = "all") +
    coord_ternary()
  expect_s3_class(ggplot2::ggplotGrob(p), "gtable")

  inset <- ggplot2::ggplot() +
    ggplot2::annotation_custom(ggplot2::ggplotGrob(p))
  expect_s3_class(ggplot2::ggplotGrob(inset), "gtable")
})

test_that("coord_ternary() checks its arguments", {
  expect_snapshot(error = TRUE, coord_ternary(limits = c(0.1, 0.2)))
  expect_snapshot(error = TRUE, coord_ternary(limits = c(0.5, 0.5, 0.1)))
  expect_snapshot(error = TRUE, coord_ternary(z_breaks = "a"))
  expect_snapshot(error = TRUE, coord_ternary(clip = "maybe"))

  p <- ggplot2::ggplot(data.frame(a = "x", b = 1), ggplot2::aes(a, b)) +
    ggplot2::geom_point() +
    coord_ternary()
  expect_snapshot(error = TRUE, ggplot2::ggplot_build(p))
})

test_that("ternary plots render", {
  skip_if_not_installed("vdiffr")
  set.seed(1)
  df <- data.frame(a = runif(20), b = runif(20), c = runif(20))
  base <- ggplot2::ggplot(df, ggplot2::aes(a, b, z = c)) +
    ggplot2::geom_point()

  vdiffr::expect_doppelganger("scatter", base + coord_ternary())
  vdiffr::expect_doppelganger(
    "scatter zoomed with titles",
    base +
      geom_ternary_intercept(x = 0.3, y = 0.3, z = 0.4, linetype = "dashed") +
      coord_ternary(limits = c(0.1, 0.1, 0.1)) +
      ggplot2::labs(x = "A", y = "B", z = "C") +
      ggplot2::theme_bw()
  )
})
