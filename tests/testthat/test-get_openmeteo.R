test_that("timezone is passed to Open-Meteo", {
  skip_on_cran()
  skip_if_offline()
  wx <- get_openmeteo(-27.47, 153.03, "2020-01-01", "2020-01-03", timezone = "auto")
  expect_equal(attr(wx, "timezone"), "Australia/Brisbane")
  expect_equal(nrow(wx), 3)

  gmt <- get_openmeteo(-27.47, 153.03, "2020-01-01", "2020-01-03")
  expect_equal(attr(gmt, "timezone"), "GMT")
})
