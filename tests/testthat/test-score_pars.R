test_that("score_pars scores every set", {
  obs  <- 2 * (1:10)
  run  <- function(p) p$a * (1:10)
  pars <- data.frame(a = c(1, 2, 3))

  res <- score_pars(pars, run, obs, scores = list(nse = nse, kge = kge))
  expect_named(res, c("a", "nse", "kge"))
  expect_equal(res$a, c(1, 2, 3))                # original order kept
  expect_equal(res$nse[2], 1)                    # a = 2 matches exactly
  expect_equal(res$kge[2], 1)
  expect_lt(res$nse[1], 1)
})

test_that("score_pars gives NA for failed runs", {
  obs  <- 2 * (1:10)
  run  <- function(p) if (p$a == 3) stop("unstable") else p$a * (1:10)
  pars <- data.frame(a = c(1, 2, 3))

  res <- score_pars(pars, run, obs)
  expect_true(is.na(res$nse[3]))
  expect_equal(res$nse[2], 1)

  short <- function(p) 1:5                        # wrong length
  expect_true(all(is.na(score_pars(pars, short, obs)$nse)))
})

test_that("score_pars only scores the window", {
  obs <- c(100, 100, 3, 4, 5)                     # first two are "warm-up"
  run <- function(p) c(0, 0, 3, 4, 5)
  res <- score_pars(data.frame(a = 1), run, obs, window = 3:5)
  expect_equal(res$nse, 1)                        # perfect once warm-up is ignored

  expect_error(score_pars(data.frame(a = 1), run, obs, scores = list(nse)))  # no name
})
