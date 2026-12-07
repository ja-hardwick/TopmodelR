## The two-HRU hillslope used for model tests
hill <- list(unit_tab = data.frame(unit = 1:2, area = c(0.5, 0.5),
                                   tanb = c(0.1, 0.05), L = c(100, 100), index = c(6, 8)),
             W_units  = matrix(c(0, 1, 0, 0), nrow = 2, byrow = TRUE),
             W_river  = c(0, 1))

run_hill <- function(rain, ...) {
  run_dynamic(rain = rain, ETp = rep(0.0001, length(rain)),
              unit_tab = hill$unit_tab, W_units = hill$W_units, W_river = hill$W_river,
              S0 = 0.05, Sr0 = 0.01, SrMax = 0.02, m = 0.01, lnTe = 2, td = 10, dt = 1, ...)
}


## Building blocks -----------------------------------------------------------
test_that("ga_capacity has the right shape", {
  cap <- ga_capacity(c(0.0001, 0.001, 0.02), k0 = 0.01, psi = 0.1, dtheta = 0.3, m = 0.01)
  expect_true(all(diff(cap) < 0))                       # falls as water soaks in
  expect_gt(cap[1], 0.01)                               # dry soil: above k0
  expect_lt(cap[3], 0.01)                               # deep: below k0 (exponential effect)

  # Very large m gives classic Green-Ampt
  expect_equal(ga_capacity(0.005, 0.01, 0.1, 0.3, m = 1e6), 0.01 * (1 + 0.1 * 0.3 / 0.005),
               tolerance = 1e-4)
})

test_that("ga_step conserves water and approaches the exact classic solution", {
  r <- ga_step(0, water = 0.03, k0 = 0.01, psi = 0.1, dtheta = 0.3, m = 0.01, dt = 1)
  expect_equal(r$infil + r$fex, 0.03)                   # nothing lost
  expect_equal(r$F, r$infil)

  pd    <- 0.1 * 0.3
  exact <- uniroot(function(F) F - pd * log(1 + F / pd) - 0.01, c(1e-6, 1))$root
  sub20 <- ga_step(0, water = 1, k0 = 0.01, psi = 0.1, dtheta = 0.3, m = 1e6, dt = 1)$F
  expect_lt(abs(sub20 - exact) / exact, 0.05)           # within 5% in the worst case

  expect_equal(ga_step(0, 0.03, k0 = Inf, 0.1, 0.3, 0.01, 1)$fex, 0)   # k0 = Inf: no excess
})


## In the model ----------------------------------------------------------------
test_that("Green-Ampt in run_dynamic conserves water", {
  rain <- c(rep(0, 5), rep(0.02, 6), rep(0, 40))        # a heavy storm
  out  <- run_hill(rain, infiltration = "green_ampt", k0 = 0.005)
  expect_lt(abs(water_balance(out, rain)["error"]), 1e-10)
  expect_gt(sum(out$qof), 0)                            # some infiltration excess happened
})

test_that("Green-Ampt with k0 = Inf matches no infiltration excess", {
  rain <- c(rep(0, 5), rep(0.02, 6), rep(0, 40))
  expect_equal(run_hill(rain, infiltration = "green_ampt", k0 = Inf)$q,
               run_hill(rain, infiltration = "constant",   k0 = Inf)$q)
})

test_that("dry soil soaks up more at first with Green-Ampt", {
  rain <- c(rep(0, 5), rep(0.02, 6), rep(0, 40))
  ga <- run_hill(rain, infiltration = "green_ampt", k0 = 0.005)
  ct <- run_hill(rain, infiltration = "constant",   k0 = 0.005)
  expect_lt(ga$qof[6], ct$qof[6])                       # first storm hour: less runoff
})

test_that("ga_reset decides when a new event starts", {
  rain <- c(rep(0.02, 4), rep(0, 3), rep(0.02, 4), rep(0, 30))   # two storms, 3 h apart
  short <- run_hill(rain, infiltration = "green_ampt", k0 = 0.005, ga_reset = 1)   # resets
  long  <- run_hill(rain, infiltration = "green_ampt", k0 = 0.005, ga_reset = 6)   # same event
  expect_lt(short$qof[8], long$qof[8])                  # fresh soil at the second storm
})
