test_that("breach_dem removes a pit", {
  skip_if_not_installed("whitebox")
  skip_if_not(isTRUE(whitebox::check_whitebox_binary()), "WhiteboxTools not installed")

  z <- outer(1:7, 1:7, function(r, c) 100 - 2 * c)   # a plane sloping east
  z[4, 4] <- 85                                        # with a pit in the middle
  dem <- terra::rast(z, extent = c(0, 350, 0, 350), crs = "EPSG:27700")

  out <- breach_dem(dem)
  pit_cell <- terra::cellFromRowCol(dem, 4, 4)

  before <- terra::values(terra::terrain(dem, v = "flowdir"))[pit_cell]
  after  <- terra::values(terra::terrain(out, v = "flowdir"))[pit_cell]

  expect_equal(before, 0)              # it was a pit
  expect_true(after != 0)              # now water can leave it
  expect_equal(dim(out), dim(dem))     # same grid
})
