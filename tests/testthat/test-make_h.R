test_that("make_h bins travel times correctly", {
  h <- make_h(dist = c(0, 1500, 2500, NA), vr = 1000, dt = 1)
  expect_equal(h, c(1, 1, 1) / 3)
  expect_equal(sum(h), 1)
})
