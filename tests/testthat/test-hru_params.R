test_that("hru_params looks up values by land use", {
  unit_tab <- data.frame(landuse = c(1, 3, 2, 1))
  lu_pars  <- data.frame(landuse = 1:3, SrMax = c(0.01, 0.03, 0.06))
  expect_equal(hru_params(unit_tab, lu_pars)$SrMax, c(0.01, 0.06, 0.03, 0.01))
  expect_error(hru_params(data.frame(landuse = 4), lu_pars))
})
