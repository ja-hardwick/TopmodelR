test_that("glue_bounds gives weighted percentiles", {
  # Equal weights: percentiles are simply the smallest, middle and largest
  b <- glue_bounds(matrix(c(1, 2, 3), nrow = 1), scores = c(0.8, 0.8, 0.8), threshold = 0.7)
  expect_equal(as.numeric(b), c(1, 2, 3))

  # A much better run pulls the median towards it
  b2 <- glue_bounds(matrix(c(1, 2, 3), nrow = 1), scores = c(0.71, 0.71, 0.9), threshold = 0.7)
  expect_equal(as.numeric(b2[, "50%"]), 3)

  # Nothing behavioural is an error
  expect_error(glue_bounds(matrix(1:3, nrow = 1), scores = c(0.5, 0.6, 0.6), threshold = 0.7))
})
