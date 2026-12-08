test_that("water balance closes: P = TF + I + c * change in Cc", {
  Cc0 <- c(0, 0.0005, 0.002)
  cov <- c(0.3, 0.7, 1)
  for (ev in c("constant", "wetness")) {
    out <- canopy_step(Cc = Cc0, P = 0.004, Eo = 0.0002, ETp = 1e-4,
                       cover = cov, S = 0.0015, evaporation = ev)
    expect_equal(out$TF + out$I + cov * (out$Cc - Cc0), rep(0.004, 3), info = ev)
  }
})

test_that("no cover means no interception", {
  out <- canopy_step(Cc = 0, P = 0.003, Eo = 0.0002, ETp = 1e-4, cover = 0, S = 0.002)
  expect_equal(out$TF, 0.003)
  expect_equal(out$I, 0)
  expect_equal(out$ETp_left, 1e-4)
})

test_that("zero capacity means all rain reaches the ground", {
  out <- canopy_step(Cc = 0, P = 0.003, Eo = 0.0002, ETp = 1e-4, cover = 0.8, S = 0)
  expect_equal(out$TF, 0.003)
  expect_equal(out$I, 0)
})

test_that("storage never exceeds S / c (eq. 9)", {
  out <- canopy_step(Cc = 0, P = 0.05, Eo = 0, ETp = 0, cover = 0.5, S = 0.001)
  expect_equal(out$Cc, 0.001 / 0.5)
})

test_that("a wet canopy dries at Eo without rain (eq. 13)", {
  out <- canopy_step(Cc = 0.001, P = 0, Eo = 0.0003, ETp = 1e-4, cover = 1, S = 0.002)
  expect_equal(out$Cc, 0.0007)
  expect_equal(out$I, 0.0003)
  expect_equal(out$TF, 0)
})

test_that("eq. 10 scales evaporation by canopy wetness", {
  # half-full canopy, no rain: Ec = (0.001 / 0.002) * Eo
  out <- canopy_step(Cc = 0.001, P = 0, Eo = 0.0004, ETp = 1e-4, cover = 1, S = 0.002,
                     evaporation = "wetness")
  expect_equal(out$I, 0.5 * 0.0004)
})

test_that("ETp left matches ETp - c * Ec / Kc when Eo = Kc * ETp", {
  Kc  <- 2; ETp <- 2e-4
  out <- canopy_step(Cc = 0.001, P = 0, Eo = Kc * ETp, ETp = ETp, cover = 0.6, S = 0.002)
  expect_equal(out$ETp_left, ETp - out$I / Kc)
})

test_that("a saturated canopy loses c * Eo per step (eqs. 11, 13)", {
  out <- canopy_step(Cc = 0.002, P = 0.01, Eo = 0.0003, ETp = 1e-4, cover = 0.7, S = 0.0014)
  expect_equal(out$I, 0.7 * 0.0003)
})
