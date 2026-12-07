test_that("hru_raster puts each HRU's value in its cells", {
  unit <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 2, 2, 3))
  unit_tab <- data.frame(unit = 1:3)

  r <- hru_raster(unit, unit_tab, c(10, 20, 30))
  expect_equal(as.vector(terra::values(r)), c(10, 20, 20, 30))

  # several maps
  r2 <- hru_raster(unit, unit_tab, rbind(c(1, 2, 3), c(4, 5, 6)), names = c("a", "b"))
  expect_equal(terra::nlyr(r2), 2)
  expect_equal(names(r2), c("a", "b"))
  expect_equal(as.vector(terra::values(r2[["b"]])), c(4, 5, 5, 6))

  expect_error(hru_raster(unit, unit_tab, c(1, 2)), "one value per HRU")
})

test_that("map_hru draws one or several maps", {
  unit <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 2, 2, 3))
  unit_tab <- data.frame(unit = 1:3)

  pdf(NULL); on.exit(dev.off())
  expect_s3_class(map_hru(unit, unit_tab, c(10, 20, 30)), "ggplot")
  expect_no_error(print(map_hru(unit, unit_tab, rbind(1:3, 4:6))))
})

test_that("map_hru labels axes in the data's coordinates or in degrees", {
  unit <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 100, ymin = 0, ymax = 100,
                      crs = "EPSG:27700", vals = c(1, 2, 2, 3))
  unit_tab <- data.frame(unit = 1:3)

  pdf(NULL); on.exit(dev.off())
  expect_no_error(print(map_hru(unit, unit_tab, c(10, 20, 30))))                    # data CRS
  expect_no_error(print(map_hru(unit, unit_tab, c(10, 20, 30), axes = "degrees")))
  expect_error(map_hru(unit, unit_tab, c(10, 20, 30), axes = "km"))                  # not an option
})
