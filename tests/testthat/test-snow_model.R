test_that("snow_model conserves water across HRUs and river", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river)
  P    <- c(rep(0.001, 72), rep(0, 168))               # 72 mm of snow...
  temp <- c(rep(-3, 120), rep(5, 120))                 # ...then a thaw
  sm   <- snow_model(P, temp, sb, z_ref = 300)

  n_cells  <- sum(!is.na(terra::values(s$dem)))
  area_u   <- as.numeric(table(terra::values(s$unit))) / n_cells
  river_ar <- 1 - sum(area_u)
  delivered <- sum(sm$liquid_hru %*% area_u) + sum(sm$liquid_river) * river_ar
  expect_equal(sum(P), delivered + tail(sm$swe, 1))
})

test_that("snow builds while cold and melts in the thaw", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river)
  sm <- snow_model(c(rep(0.001, 72), rep(0, 168)), c(rep(-3, 120), rep(5, 120)),
                   sb, z_ref = 300)
  expect_equal(max(sm$swe), 0.072)                     # all fell as snow
  expect_equal(sum(sm$liquid_hru[1:120, ]), 0)         # nothing liquid while frozen
  expect_lt(tail(sm$swe, 1), max(sm$swe))              # the thaw melted some
})

test_that("higher bands are colder", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river)
  sm <- snow_model(rep(0.001, 24), rep(0.5, 24), sb, z_ref = 245)   # just above freezing at the bottom
  expect_lt(sum(sm$swe_band[24, 1]), sum(sm$swe_band[24, 4]))      # more snow at the top
})

test_that("scf enlarges the snowpack and precip counts it", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river)
  P  <- c(rep(0.001, 72), rep(0, 168))
  sm <- snow_model(P, c(rep(-3, 120), rep(5, 120)), sb, z_ref = 300, scf = 1.3)
  expect_equal(max(sm$swe), 0.072 * 1.3)
  expect_equal(sum(sm$precip), 0.072 * 1.3)
})
