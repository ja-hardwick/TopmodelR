test_that("sample_pars samples within the ranges", {
  p <- sample_pars(200, a = c(1, 2), b = c(0.001, 1), log = "b", seed = 1)
  expect_equal(dim(p), c(200, 2))
  expect_named(p, c("a", "b"))
  expect_true(all(p$a >= 1 & p$a <= 2))
  expect_true(all(p$b >= 0.001 & p$b <= 1))
  # log-uniform: about half the values below the geometric middle, sqrt(0.001 * 1)
  expect_gt(mean(p$b < sqrt(0.001)), 0.35)
})

test_that("sample_pars is repeatable with a seed", {
  expect_equal(sample_pars(5, a = c(0, 1), seed = 3),
               sample_pars(5, a = c(0, 1), seed = 3))
})

test_that("sample_pars rejects bad ranges", {
  expect_error(sample_pars(5, c(0, 1)))                            # no name
  expect_error(sample_pars(5, a = c(2, 1)))                        # lower > upper
  expect_error(sample_pars(5, a = 1))                              # one number
  expect_error(sample_pars(5, a = c(0, 1), log = "b"))             # unknown log name
  expect_error(sample_pars(5, a = c(-1, 1), log = "a"))            # log of a negative
})
