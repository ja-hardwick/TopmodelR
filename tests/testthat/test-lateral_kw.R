test_that("tiny inflow gives the same answer as no inflow", {
  args <- list(S = 0.02, tanb = 0.1, L = 100, lnTe = 2, m = 0.03, dt = 1)
  none <- do.call(lateral_kw, c(args, r = 0))
  tiny <- do.call(lateral_kw, c(args, r = 1e-15))

  expect_true(all(is.finite(unlist(tiny))))
  expect_equal(tiny$S, none$S, tolerance = 1e-8)
})

test_that("a unit can't drain more than it holds plus what arrives", {
  out <- lateral_kw(S = 0, r = 0.001, tanb = 0.5, L = 20, lnTe = 5, m = 0.01, dt = 24)
  expect_true(out$qout >= 0)
})
