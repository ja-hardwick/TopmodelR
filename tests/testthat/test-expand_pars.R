test_that("expand_pars passes single parameters through unchanged", {
  unit_tab <- data.frame(unit = 1:4, landcover = c(1, 2, 2, 1))
  p <- data.frame(m = 0.005, lnTe = 4)

  out <- expand_pars(p, unit_tab)
  expect_equal(out$m, 0.005)
  expect_equal(out$lnTe, 4)
})

test_that("expand_pars matches grouped parameters to each HRU", {
  unit_tab <- data.frame(unit = 1:4, landcover = c(1, 2, 2, 1))
  p <- data.frame(m_1 = 0.004, m_2 = 0.01, lnTe = 4)

  out <- expand_pars(p, unit_tab)
  expect_equal(out$m, c(0.004, 0.01, 0.01, 0.004))
  expect_equal(out$lnTe, 4)
  expect_named(out, c("lnTe", "m"))
})

test_that("expand_pars works with another grouping column", {
  unit_tab <- data.frame(unit = 1:3, landcover = c(1, 1, 1), soil = c(2, 1, 2))
  p <- data.frame(m_1 = 0.004, m_2 = 0.01)

  expect_equal(expand_pars(p, unit_tab, by = "soil")$m, c(0.01, 0.004, 0.01))
})

test_that("expand_pars leaves names like rain_mult alone", {
  unit_tab <- data.frame(unit = 1:2, landcover = c(1, 2))
  p <- data.frame(rain_mult = 1.1, m_1 = 0.004, m_2 = 0.01)

  expect_equal(expand_pars(p, unit_tab)$rain_mult, 1.1)
})

test_that("expand_pars errors when an HRU's group has no value", {
  unit_tab <- data.frame(unit = 1:3, landcover = c(1, 2, 3))
  p <- data.frame(m_1 = 0.004, m_2 = 0.01)       # no m_3

  expect_error(expand_pars(p, unit_tab), "no m value")
})
