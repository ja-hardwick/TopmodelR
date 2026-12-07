D <- seq(0, 0.1, by = 0.01)

# transmissivity() ----------------------------------------------------------

test_that("every profile gives 1 at zero deficit and falls with deficit", {
  for (p in list(list(profile = "exponential"),
                 list(profile = "power", Dmax = 0.1),
                 list(profile = "bounded", Dmax = 0.1),
                 list(profile = "double", m2 = 0.1))) {
    f <- do.call(transmissivity, c(list(D = D, m = 0.02), p))
    expect_equal(f[1], 1)
    expect_true(all(diff(f) <= 0))
  }
})

test_that("power and bounded reach zero at Dmax", {
  expect_equal(transmissivity(0.1, "power", m = 0.02, Dmax = 0.1), 0)
  expect_equal(transmissivity(0.1, "bounded", m = 0.02, Dmax = 0.1), 0)
  expect_equal(transmissivity(0.2, "bounded", m = 0.02, Dmax = 0.1), 0)
})

test_that("double with all of T0 in the fast layer is exponential", {
  expect_equal(transmissivity(D, "double", m = 0.02, m2 = 0.5, share = 1),
               transmissivity(D, "exponential", m = 0.02))
})

test_that("missing settings give clear errors", {
  expect_error(transmissivity(D, "power", m = 0.02), "needs `Dmax`")
  expect_error(transmissivity(D, "double", m = 0.02), "needs `m2`")
})

# lateral_step(): the numerical solver ---------------------------------------

test_that("lateral_step matches the exact exponential solution", {
  args  <- list(S = c(0.01, 0.05, 0.1), r = c(0, 0.002, 0.01),
                tanb = 0.1, L = 50, lnTe = 1, dt = 1)
  exact <- do.call(lateral_kw, c(args, m = 0.02))
  num   <- do.call(lateral_step, c(args, n_sub = 200, profile = "exponential", m = 0.02))
  expect_equal(num$S, exact$S, tolerance = 1e-3)
  expect_equal(num$qout, exact$qout, tolerance = 1e-3)
})

test_that("a bounded unit never drains past Dmax", {
  out <- lateral_step(S = 0.09, r = 0, tanb = 0.5, L = 10, lnTe = 3, dt = 1000,
                      profile = "bounded", m = 0.02, Dmax = 0.1)
  expect_lte(out$S, 0.1 + 1e-12)
  expect_gte(out$qout, 0)
})

test_that("lateral_step closes the water balance", {
  out <- lateral_step(S = c(0.02, 0.04), r = c(0.001, 0.003), tanb = 0.1, L = 50,
                      lnTe = 1, dt = 1, profile = "power", m = 0.02, Dmax = 0.1)
  expect_equal(out$qout, out$S - c(0.02, 0.04) + c(0.001, 0.003))
  expect_true(all(out$qout >= 0))
})

# lateral_bounded(): the exact bounded solution ------------------------------

test_that("lateral_bounded matches the numerical solver", {
  args  <- list(S = c(0.01, 0.05, 0.09), r = c(0, 0.002, 0.01),
                tanb = 0.1, L = 50, lnTe = 1, dt = 1)
  exact <- do.call(lateral_bounded, c(args, m = 0.02, Dmax = 0.1))
  num   <- do.call(lateral_step, c(args, n_sub = 200, profile = "bounded",
                                   m = 0.02, Dmax = 0.1))
  expect_equal(exact$S, num$S, tolerance = 1e-3)
})

test_that("lateral_bounded never drains past Dmax", {
  out <- lateral_bounded(S = 0.09, r = 0, tanb = 0.5, L = 10, lnTe = 3,
                         m = 0.02, Dmax = 0.1, dt = 1000)
  expect_lte(out$S, 0.1 + 1e-12)
  expect_gte(out$qout, 0)
})

test_that("a very deep Dmax gives the exponential result", {
  a <- lateral_bounded(S = 0.03, r = 0.002, tanb = 0.1, L = 50, lnTe = 1,
                       m = 0.02, Dmax = 5, dt = 1)
  b <- lateral_kw(S = 0.03, r = 0.002, tanb = 0.1, L = 50, lnTe = 1, m = 0.02, dt = 1)
  expect_equal(a, b)
})

test_that("a saturated unit drains at the saturated rate, no faster", {
  # S = 0 with heavy inflow: full from the start, so outflow = a * dt
  a   <- exp(1) * 0.1 / 50
  out <- lateral_kw(S = 0, r = 0.05, tanb = 0.1, L = 50, lnTe = 1, m = 0.02, dt = 1)
  expect_equal(out$qout, a * 1)
  expect_lt(out$S, 0)                     # the rest is return flow
})
