test_that("get_openmeteo checks its dates without going online", {
  expect_error(get_openmeteo(54.49, -2.09, "2003-09-07", "2003-09-01"), "before start")
})

test_that("get_openmeteo downloads a week of weather", {
  skip_on_cran()
  skip_if_offline("archive-api.open-meteo.com")

  wx <- get_openmeteo(54.49, -2.09, "2003-09-01", "2003-09-07")
  expect_named(wx, c("date", "tmax", "tmin", "wind", "et0"))
  expect_equal(nrow(wx), 7)
  expect_s3_class(wx$date, "Date")
  expect_true(all(wx$tmax >= wx$tmin))
  expect_true(all(wx$wind > 0))
})
