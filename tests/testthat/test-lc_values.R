test_that("lc_values gives each HRU its group's value", {
  unit_tab <- data.frame(unit = 1:4, landcover = c(1, 2, 2, 3),
                         landcover_name = c("bog", "moorland", "moorland", "pasture"))

  expect_equal(lc_values(unit_tab, bog = 1, moorland = 2, pasture = 3), c(1, 2, 2, 3))
  expect_equal(lc_values(unit_tab, `1` = 1, `2` = 2, `3` = 3), c(1, 2, 2, 3))   # by number

  expect_error(lc_values(unit_tab, bog = 1, moorland = 2), "no value given for: pasture")
  expect_error(lc_values(unit_tab, bog = 1, moorland = 2, pastue = 3), "not found in unit_tab")
  expect_error(lc_values(unit_tab, 1, 2, 3), "give each value a name")
  expect_error(lc_values(unit_tab[, 1:2], bog = 1, moorland = 2, pasture = 3), "landcover_name")
})

test_that("lc_values works for other groupings", {
  unit_tab <- data.frame(unit = 1:3, landcover = 1, band = c(1, 2, 1))
  expect_equal(lc_values(unit_tab, `1` = 10, `2` = 20, by = "band"), c(10, 20, 10))
})
