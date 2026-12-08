test_that("hourly weather comes back with one row per hour", {
  skip_on_cran()
  skip_if_offline()
  wx <- get_openmeteo_hourly(54.49, -2.09, "2003-12-01", "2003-12-02")
  expect_equal(nrow(wx), 48)
  expect_named(wx, c("time", "temp", "rh", "vpd", "wind10", "wind100", "sw", "precip"))
  expect_s3_class(wx$time, "POSIXct")
  expect_true(all(wx$sw >= 0))
  expect_true(all(wx$rh >= 0 & wx$rh <= 100))
  expect_equal(attr(wx, "timezone"), "GMT")
})

test_that("night-time radiation is zero in a northern winter", {
  skip_on_cran()
  skip_if_offline()
  wx <- get_openmeteo_hourly(54.49, -2.09, "2003-12-21", "2003-12-21")
  expect_equal(wx$sw[1:6], rep(0, 6))      # midnight to 6 am
})

test_that("bad dates are refused", {
  expect_error(get_openmeteo_hourly(54.49, -2.09, "2003-12-05", "2003-12-01"), "before start")
})
