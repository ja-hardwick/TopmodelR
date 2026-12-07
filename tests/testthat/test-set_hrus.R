test_that("set_hrus changes only the chosen HRUs", {
  unit_tab <- data.frame(unit = 1:4, band = c(1, 1, 2, 2),
                         landcover_name = c("bog", "pasture", "pasture", "bog"))
  x <- c(1, 1, 1, 1)

  expect_equal(set_hrus(x, unit_tab, where = landcover_name == "pasture" & band == 1, value = 3),
               c(1, 3, 1, 1))
  expect_equal(set_hrus(x, unit_tab, where = band == 2, value = 5), c(1, 1, 5, 5))
  expect_equal(set_hrus(2, unit_tab, where = band == 1, value = 9), c(9, 9, 2, 2))   # single start value

  # The user's own variables can be used in the condition
  max_band <- 1
  expect_equal(set_hrus(x, unit_tab, where = band <= max_band, value = 0), c(0, 0, 1, 1))
})

test_that("set_hrus gives clear errors", {
  unit_tab <- data.frame(unit = 1:2, band = c(1, 2))
  expect_error(set_hrus(c(1, 1), unit_tab, where = "band", value = 3), "condition")
  expect_error(set_hrus(c(1, 1, 1), unit_tab, where = band == 1, value = 3), "one value per HRU")
})
