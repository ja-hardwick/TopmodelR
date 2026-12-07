test_that("animate_hru writes a GIF", {
  skip_if_not_installed("gifski")
  unit <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 2, 2, 3))
  unit_tab <- data.frame(unit = 1:3)
  f <- tempfile(fileext = ".gif")

  out <- animate_hru(unit, unit_tab, rbind(1:3, 4:6, 7:9), file = f, width = 100, height = 100)
  expect_equal(out, f)
  expect_true(file.exists(f))
})

test_that("animate_hru accepts both axes options", {
  skip_if_not_installed("gifski")
  unit <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 400,
                      crs = "EPSG:27700", vals = rep(1:4, each = 4))
  unit_tab <- data.frame(unit = 1:4)
  values   <- matrix(c(1, 2, 3, 4,
                       2, 3, 4, 5,
                       3, 4, 5, 6), nrow = 3, byrow = TRUE)   # 3 frames x 4 HRUs

  f1 <- tempfile(fileext = ".gif")
  f2 <- tempfile(fileext = ".gif")
  animate_hru(unit, unit_tab, values, file = f1, axes = "data")
  animate_hru(unit, unit_tab, values, file = f2, axes = "degrees")
  expect_true(file.exists(f1))
  expect_true(file.exists(f2))
  expect_error(animate_hru(unit, unit_tab, values, file = f1, axes = "km"))
})
