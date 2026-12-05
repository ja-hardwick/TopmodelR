test_that("glue_run keeps behavioural sets and makes bounds", {
  pars    <- data.frame(a = c(1, 2, 3, 10))
  scores  <- c(0.8, 0.8, 0.8, 0.5)              # the last set is not behavioural
  run_fun <- function(p) rep(p$a, 4)            # a "model" that returns its parameter

  g <- glue_run(pars, scores, run_fun, threshold = 0.7)
  expect_equal(g$n, 3)
  expect_equal(nrow(g$bounds), 4)               # one row per time step
  expect_equal(as.numeric(g$bounds[1, ]), c(1, 2, 3))

  expect_error(glue_run(pars, scores[1:3], run_fun))           # wrong number of scores
  expect_error(glue_run(pars, scores, run_fun, threshold = 0.9))  # nothing behavioural
})
