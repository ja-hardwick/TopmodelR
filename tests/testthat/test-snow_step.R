test_that("cold precipitation is all snow, warm is all rain", {
  a <- snow_step(swe = 0, P = 0.002, temp = -5)
  expect_equal(c(a$snowfall, a$rain, a$liquid, a$swe), c(0.002, 0, 0, 0.002))
  b <- snow_step(swe = 0, P = 0.002, temp = 5)
  expect_equal(c(b$snowfall, b$rain), c(0, 0.002))
})

test_that("half rain, half snow at the middle of the transition", {
  r <- snow_step(swe = 0, P = 0.002, temp = 0, Tt = 0, TTI = 2)
  expect_equal(r$snowfall, 0.001)
})

test_that("melt follows the degree-day rate", {
  # 3 mm/deg C/day at 4 deg C for one hour = 0.5 mm
  r <- snow_step(swe = 0.05, P = 0, temp = 4, DDF = 0.003, dt = 1)
  expect_equal(r$melt, 0.0005)
  expect_equal(snow_step(swe = 0.05, P = 0, temp = -2)$melt, 0)   # no melt below Tm
})

test_that("melt never exceeds the pack", {
  r <- snow_step(swe = 0.0001, P = 0, temp = 20)
  expect_equal(c(r$swe, r$melt), c(0, 0.0001))
})

test_that("water is conserved", {
  set.seed(1)
  swe <- runif(10, 0, 0.05); P <- runif(10, 0, 0.005); temp <- runif(10, -5, 8)
  r <- snow_step(swe, P, temp)
  expect_equal(swe + P, r$swe + r$liquid)
})

test_that("TTI = 0 gives a sharp threshold", {
  r <- snow_step(swe = 0, P = 0.001, temp = c(-0.1, 0.1), TTI = 0)
  expect_equal(r$snowfall, c(0.001, 0))
})

test_that("scf scales snowfall but not rain", {
  a <- snow_step(swe = 0, P = 0.002, temp = -5, scf = 1.3)
  expect_equal(a$snowfall, 0.0026)
  b <- snow_step(swe = 0, P = 0.002, temp = 5, scf = 1.3)
  expect_equal(b$rain, 0.002)
})

test_that("water is conserved with scf (counting corrected snowfall as input)", {
  set.seed(1)
  swe <- runif(10, 0, 0.05); P <- runif(10, 0, 0.005); temp <- runif(10, -5, 8)
  r <- snow_step(swe, P, temp, scf = 1.4)
  expect_equal(swe + r$rain + r$snowfall, r$swe + r$liquid)
})
