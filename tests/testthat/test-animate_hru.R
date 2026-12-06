test_that("animate_hru writes a GIF", {
  skip_if_not_installed("gifski")
  unit <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 2, 2, 3))
  unit_tab <- data.frame(unit = 1:3)
  f <- tempfile(fileext = ".gif")

  out <- animate_hru(unit, unit_tab, rbind(1:3, 4:6, 7:9), file = f, width = 100, height = 100)
  expect_equal(out, f)
  expect_true(file.exists(f))
})
