test_that("kge is 1 for a perfect match and penalises volume bias", {
  obs <- c(1, 2, 3, 4, 5)
  expect_equal(kge(obs, obs), 1)

  # 20% too low: r = 1, alpha = beta = 0.8
  expect_equal(kge(obs, obs * 0.8), 1 - sqrt(0.08))

  # Missing values are skipped
  expect_equal(kge(c(obs, NA), c(obs * 0.8, 3)), 1 - sqrt(0.08))
})
