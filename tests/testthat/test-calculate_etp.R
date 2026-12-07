test_that("hourly ETp adds up to the daily totals", {
  date <- as.Date("2025-06-01") + 0:2
  time <- seq(as.POSIXct("2025-06-01", tz = "UTC"), by = "hour", length.out = 72)
  tmax <- c(18, 20, 22); tmin <- c(8, 9, 10)

  daily  <- calculate_etp("oudin", tmax, tmin, date, lat = 54)
  hourly <- calculate_etp("oudin", tmax, tmin, date, lat = 54, time = time)

  expect_length(hourly, 72)
  expect_equal(sum(hourly), sum(daily))
})

test_that("ETp starts before 6 am in a northern summer", {
  date <- as.Date("2025-06-21")
  time <- seq(as.POSIXct("2025-06-21", tz = "UTC"), by = "hour", length.out = 24)
  hourly <- calculate_etp("oudin", 20, 10, date, lat = 54, time = time)
  expect_gt(hourly[5], 0)    # 04:00-05:00
})

test_that("Penman-Monteith gives positive summer ETp", {
  date <- as.Date("2025-06-21")
  et <- calculate_etp("penman_monteith", 20, 10, date, lat = 54, wind = 3, elev = 100)
  expect_gt(et, 0)
})
