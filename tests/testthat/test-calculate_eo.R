wx <- data.frame(time = as.POSIXct("2003-12-01 00:00", tz = "GMT") + 3600 * 0:47,
                 temp = 6, rh = 90, vpd = 0.1, wind10 = 5, wind100 = 9,
                 sw = rep(c(rep(0, 8), rep(100, 8), rep(0, 8)), 2))

test_that("wet-canopy evaporation is positive and of a sensible size", {
  eo <- calculate_eo(wx, lat = 54.5, elev = 400, hc = 15, LAI = 3)
  expect_length(eo, 48)
  expect_true(all(eo > 0))                         # including at night
  expect_true(all(eo * 1000 < 2))                  # under 2 mm/h
})

test_that("evaporation rises with wind and with vapour pressure deficit", {
  base  <- calculate_eo(wx, 54.5, 400, hc = 15, LAI = 3)
  windy <- calculate_eo(transform(wx, wind10 = 10, wind100 = 18), 54.5, 400, 15, 3)
  dry   <- calculate_eo(transform(wx, vpd = 0.3), 54.5, 400, 15, 3)
  expect_true(all(windy > base))
  expect_true(all(dry > base))
})

test_that("a forest evaporates faster than short vegetation", {
  eo <- calculate_eo(wx, 54.5, 400, hc = c(0.5, 15), LAI = 3)
  expect_equal(dim(eo), c(48, 2))
  expect_true(all(eo[, 2] > eo[, 1]))
})

test_that("zero canopy height gives zero, and missing columns are caught", {
  expect_equal(calculate_eo(wx, 54.5, 400, hc = 0, LAI = 3), rep(0, 48))
  expect_error(calculate_eo(wx[, -2], 54.5, 400, 15, 3), "temp")
})
