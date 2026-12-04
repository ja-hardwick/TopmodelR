test_that("plot_dotty draws one panel per parameter", {
  pars <- sample_pars(50, a = c(0, 2), b = c(0.01, 1), log = "b", seed = 1)
  pars$nse <- 1 - (pars$a - 1)^2
  pars$nse[1] <- NA                                    # a failed run

  pdf(NULL); on.exit(dev.off())
  p <- plot_dot_plot(pars, pars = c("a", "b"), threshold = 0.8, log = "b")
  expect_s3_class(p, "ggplot")
  expect_no_error(print(p))

  expect_equal(nrow(p$data), 2 * 49)                    # NA run dropped, 2 parameters
  expect_equal(levels(p$data$parameter), c("a", "log10(b)"))
})
