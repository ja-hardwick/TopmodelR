test_that("channel distance increases up the valley", {
  x    <- (1:21 - 11) * 50
  y    <- (30:1 - 1) * 50
  elev <- outer(y, x, function(y, x) 300 + 0.10 * abs(x) + 0.02 * y)
  dem  <- terra::rast(elev, extent = c(0, 21 * 50, 0, 30 * 50), crs = "EPSG:27700")

  u  <- build_hrus(dem, river_cells = 40, n_band = 2, n_ti = 2)
  cd <- terra::as.matrix(channel_distance(dem, u$river), wide = TRUE)

  expect_equal(cd[30, 11], 0)               # the outlet, bottom of the centre column
  expect_gt(cd[10, 11], cd[20, 11])         # farther up the river is farther away
  expect_equal(cd[20, 5], cd[20, 11])       # a hillside cell takes its river cell's distance
})
