test_that("day length is about 12 hours at the equator all year", {
  d <- as.Date(c("2025-03-21", "2025-06-21", "2025-12-21"))
  expect_true(all(abs(day_length(d, 0)$hours - 12) < 0.2))
})

test_that("day length at 54 N in June is about 17 hours", {
  h <- day_length(as.Date("2025-06-21"), 54)$hours
  expect_gt(h, 16.5)
  expect_lt(h, 17.3)
})

test_that("the southern hemisphere mirrors the northern", {
  d <- as.Date("2025-06-21")
  expect_equal(day_length(d, -54)$hours, 24 - day_length(d, 54)$hours)
})

test_that("polar day and polar night are handled", {
  expect_equal(day_length(as.Date("2025-06-21"), 70)$hours, 24)
  expect_equal(day_length(as.Date("2025-12-21"), 70)$hours, 0)
})

test_that("spread_daily keeps each day's total", {
  date <- as.Date("2025-06-01") + 0:4
  time <- seq(as.POSIXct("2025-06-01", tz = "UTC"), by = "hour", length.out = 5 * 24)
  mm   <- c(1, 2, 3, 4, 5)
  out  <- spread_daily(mm, date, time, lat = 54)
  daily <- tapply(out, as.Date(format(time, "%Y-%m-%d")), sum)
  expect_equal(as.vector(daily), mm / 1000)
})

test_that("spread_daily gives no ETp at night", {
  time <- seq(as.POSIXct("2025-12-21", tz = "UTC"), by = "hour", length.out = 24)
  out  <- spread_daily(1, as.Date("2025-12-21"), time, lat = 54)
  expect_equal(out[1:6], rep(0, 6))      # midnight to 6 am in midwinter
  expect_equal(out[20:24], rep(0, 5))    # 7 pm to midnight
})

test_that("polar night spreads the total evenly", {
  time <- seq(as.POSIXct("2025-12-21", tz = "UTC"), by = "hour", length.out = 24)
  out  <- spread_daily(0.24, as.Date("2025-12-21"), time, lat = 75)
  expect_equal(out, rep(0.24 / 24 / 1000, 24))
})

test_that("a daily time step gets the whole total", {
  date <- as.Date("2025-06-01") + 0:2
  time <- as.POSIXct(date, tz = "UTC")
  expect_equal(spread_daily(c(1, 2, 3), date, time, lat = 54), c(1, 2, 3) / 1000)
})

test_that("spread_daily stops when a day is missing", {
  time <- seq(as.POSIXct("2025-06-01", tz = "UTC"), by = "hour", length.out = 48)
  expect_error(spread_daily(1, as.Date("2025-06-01"), time, lat = 54), "not in `date`")
})
