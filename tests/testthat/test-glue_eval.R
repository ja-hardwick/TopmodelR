test_that("glue_eval counts observations inside, above and below the band", {
  b <- cbind("5%" = c(1, 1, 1, 1), "50%" = c(2, 2, 2, 2), "95%" = c(3, 3, 3, 3))
  obs <- c(2, 4, 0.5, 2)                     # inside, above, below, inside

  e <- glue_eval(b, obs)
  expect_equal(unname(e["containment"]), 0.5)
  expect_equal(unname(e["above"]), 0.25)
  expect_equal(unname(e["below"]), 0.25)
  expect_equal(unname(e["volume"]), 8 / 8.5)

  # window and missing observations
  expect_equal(unname(glue_eval(b, c(NA, 4, 2, 2), window = 2:4)["containment"]), 2 / 3)

  # no median column: volume is NA
  expect_true(is.na(glue_eval(b[, c("5%", "95%")], obs)["volume"]))
})
