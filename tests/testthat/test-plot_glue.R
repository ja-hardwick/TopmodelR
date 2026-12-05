test_that("plot_glue draws and returns a ggplot", {
  set.seed(1)
  b <- glue_bounds(matrix(runif(30), nrow = 10),
                   scores = c(0.8, 0.9, 0.75), threshold = 0.7)

  pdf(NULL)
  on.exit(dev.off())

  p <- plot_glue(b, obs = runif(10))
  expect_s3_class(p, "ggplot")
  expect_no_error(print(p))

  # without obs, and with custom times
  expect_no_error(print(plot_glue(b, time = seq(as.POSIXct("2005-10-01", tz = "UTC"),
                                                by = "hour", length.out = 10))))
})

test_that("plot_glue converts to cumecs", {
  b <- glue_bounds(matrix(c(0.001, 0.002, 0.003), nrow = 1),
                   scores = c(0.8, 0.8, 0.8), threshold = 0.7)

  expect_error(plot_glue(b, cumecs = TRUE), "area")

  p <- plot_glue(b, cumecs = TRUE, area = 3.6)
  expect_equal(p$data$upper, unname(to_cumecs(b[, "95%"], area = 3.6)))
  expect_equal(p$data$upper, 3)               # 3 mm/h over 3.6 km2 = 3 m3/s
})
