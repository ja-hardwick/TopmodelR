test_that("exchange conserves water", {
  area    <- c(0.5, 0.3, 0.2)
  W_units <- matrix(c(0, 0.7, 0.2,
                      0, 0,   0.5,
                      0, 0,   0), nrow = 3, byrow = TRUE)
  W_river <- c(0.1, 0.5, 1)
  qout    <- c(0.002, 0.001, 0.003)

  ex <- exchange(qout, area, W_units, W_river)
  expect_equal(sum(ex$qin * area) + ex$q_river, sum(qout * area))
})
