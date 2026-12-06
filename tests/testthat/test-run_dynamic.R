test_that("dynamic model conserves water", {
  unit_tab <- data.frame(area = c(0.6, 0.4), tanb = c(0.1, 0.05), L = c(200, 100))
  W_units  <- matrix(c(0, 1,
                       0, 0), nrow = 2, byrow = TRUE)   # unit 1 drains to unit 2
  W_river  <- c(0, 1)                                    # unit 2 drains to the river

  rain <- c(0, 0.005, 0.01, 0.002, 0, 0, 0, 0)
  ETp  <- rep(0.0001, 8)

  out <- run_dynamic(rain = rain, ETp = ETp, unit_tab = unit_tab,
                     W_units = W_units, W_river = W_river,
                     S0 = 0.02, Sr0 = 0.01, SrMax = 0.04,
                     m = 0.03, lnTe = 2, td = 50, dt = 1, k0 = 0.004)

  expect_equal(sum(rain) - sum(out$qtot) - sum(out$ea),
               (0.02 - tail(out$s, 1)) + (0.01 - tail(out$srz, 1)) +
                 tail(out$suz, 1) + tail(out$sur, 1))
})

test_that("water balance holds with parameters per HRU", {
  unit_tab <- data.frame(area = c(0.6, 0.4), tanb = c(0.1, 0.05), L = c(200, 100))
  W_units  <- matrix(c(0, 1, 0, 0), nrow = 2, byrow = TRUE)
  W_river  <- c(0, 1)
  rain <- c(0, 0.005, 0.01, 0.002, 0, 0, 0, 0)
  ETp  <- rep(0.0001, 8)

  out <- run_dynamic(rain = rain, ETp = ETp, unit_tab = unit_tab,
                     W_units = W_units, W_river = W_river,
                     S0 = 0.02, Sr0 = 0.01, SrMax = c(0.01, 0.05),
                     m = c(0.003, 0.02), lnTe = c(1, 3), td = c(10, 50),
                     dt = 1, k0 = c(Inf, 0.004))

  expect_equal(sum(rain) - sum(out$qtot) - sum(out$ea),
               (0.02 - tail(out$s, 1)) + (0.01 - tail(out$srz, 1)) +
                 tail(out$suz, 1) + tail(out$sur, 1))
})

test_that("run_dynamic keeps per-HRU states on request", {
  unit_tab <- data.frame(unit = 1:2, area = c(0.5, 0.5),
                         tanb = c(0.1, 0.05), L = c(100, 100), index = c(6, 8))
  W_units  <- matrix(c(0, 1, 0, 0), nrow = 2, byrow = TRUE)
  W_river  <- c(0, 1)
  rain <- c(rep(0, 5), rep(0.005, 5), rep(0, 20))       # a storm in the middle

  args <- list(rain = rain, ETp = rep(0.0001, 30), unit_tab = unit_tab,
               W_units = W_units, W_river = W_river, S0 = 0.02, Sr0 = 0.01,
               SrMax = 0.05, m = 0.01, lnTe = 2, td = 10, dt = 1)

  out <- do.call(run_dynamic, c(args, keep_hru = TRUE))
  h   <- hru_states(out)

  expect_named(h, c("S", "Srz", "Suz"))
  expect_equal(dim(h$S), c(30, 2))                      # time steps x HRUs

  # HRU states add up to the catchment totals
  expect_equal(as.vector(h$S   %*% unit_tab$area), out$s)
  expect_equal(as.vector(h$Srz %*% unit_tab$area), out$srz)
  expect_equal(as.vector(h$Suz %*% unit_tab$area), out$suz)

  # off by default
  out2 <- do.call(run_dynamic, args)
  expect_null(attr(out2, "hru"))
  expect_error(hru_states(out2), "keep_hru")
  expect_equal(out2$q, out$q)                           # keeping states changes nothing else
})
