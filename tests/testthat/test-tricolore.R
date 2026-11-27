test_that("Tricolore() checks its arguments", {
  P <- as.data.frame(prop.table(matrix(runif(30), 10), margin = 1))
  expect_snapshot(error = TRUE, Tricolore(p1 = "V1", p2 = "V2", p3 = "V3"))
  expect_snapshot(error = TRUE, Tricolore(P, p1 = "V1", p3 = "V3"))
  expect_snapshot(error = TRUE, Tricolore(P, p1 = "Foo1", p2 = "V2", p3 = "V3"))
  expect_snapshot(error = TRUE, Tricolore(as.matrix(P), "V1", "V2", "V3"))
  expect_snapshot(error = TRUE, Tricolore(P, p1 = 1, p2 = 2, p3 = 3))
  expect_snapshot(
    error = TRUE,
    Tricolore(transform(P, V2 = as.character(V2)), "V1", "V2", "V3")
  )
  expect_snapshot(error = TRUE, Tricolore(transform(P, V3 = -V3), "V1", "V2", "V3"))
  expect_snapshot(error = TRUE, Tricolore(P, "V1", "V2", "V3", breaks = 1.5))
  expect_snapshot(error = TRUE, Tricolore(P, "V1", "V2", "V3", hue = 2))
  expect_snapshot(error = TRUE, Tricolore(P, "V1", "V2", "V3", center = c(1, 1, 1)))
  expect_snapshot(error = TRUE, Tricolore(P, "V1", "V2", "V3", label_as = "x"))
  expect_snapshot(error = TRUE, TricoloreSextant(P, "V1", "V2", "V3", values = "red"))
})

# NA, Inf, NaN are allowed and are expected to return NA as color
test_that("NA, Inf, NaNs in input return NA in output", {
  for (bad in c(NA, Inf, NaN)) {
    P <- data.frame(a = c(1, bad), b = c(0, 0.5), c = c(0, 0.2))
    tric <- Tricolore(P, "a", "b", "c", breaks = Inf)
    expect_equal(tric$rgb, c("#F0C500", NA))
    expect_s3_class(tric$key, "ggplot")
    expect_no_warning(ggplot2::ggplotGrob(tric$key))
  }
})

test_that("legend = FALSE returns colors only", {
  P <- as.data.frame(prop.table(matrix(runif(30), 10), margin = 1))
  expect_type(Tricolore(P, "V1", "V2", "V3", legend = FALSE), "character")
  expect_type(TricoloreSextant(P, "V1", "V2", "V3", legend = FALSE), "character")
})

test_that("keys are ternary ggplots titled by the input variables", {
  P <- as.data.frame(prop.table(matrix(runif(30), 10), margin = 1))
  key <- Tricolore(P, "V1", "V2", "V3")$key
  expect_s3_class(key@coordinates, "CoordTernary")
  expect_contains(grob_labels(ggplot2::ggplotGrob(key)), c("V1", "V2", "V3"))
})

test_that("color keys render", {
  skip_if_not_installed("vdiffr")
  set.seed(1)
  P <- as.data.frame(prop.table(matrix(runif(150), ncol = 3), 1))

  vdiffr::expect_doppelganger(
    "tricolore default",
    Tricolore(P, "V1", "V2", "V3")$key
  )
  vdiffr::expect_doppelganger(
    "tricolore continuous",
    Tricolore(P, "V1", "V2", "V3", breaks = Inf, show_data = FALSE)$key
  )
  vdiffr::expect_doppelganger(
    "tricolore centered cropped",
    Tricolore(P, "V1", "V2", "V3", center = NA, breaks = 6, crop = TRUE)$key
  )
  vdiffr::expect_doppelganger(
    "sextant default",
    TricoloreSextant(P, "V1", "V2", "V3")$key
  )
  vdiffr::expect_doppelganger(
    "sextant centered",
    TricoloreSextant(P, "V1", "V2", "V3", center = NA)$key
  )
})
