# A small synthetic valley draining south, used by every test in this file
make_valley <- function() {
  nr <- 30; nc <- 21
  z  <- outer(1:nr, 1:nc, function(i, j) 100 + (nr - i) + 2 * abs(j - 11))
  dem <- terra::rast(nrows = nr, ncols = nc, xmin = 0, xmax = nc * 50,
                     ymin = 0, ymax = nr * 50, crs = "EPSG:27700")
  terra::values(dem) <- as.vector(t(z))
  dem
}

## Settings for a small catchment
hru_args <- list(river_cells = 20, band_width = 200, n_band = 4, n_ti = 4)


# 1. Quantile classes (existing test) ------------------------------------
test_that("build_hrus quantile classes spread cells evenly", {
  dem <- make_valley()
  ue <- do.call(build_hrus, c(list(dem), hru_args, ti_breaks = "equal",    separate_river = FALSE))
  uq <- do.call(build_hrus, c(list(dem), hru_args, ti_breaks = "quantile", separate_river = FALSE))

  # Both cover the catchment, and every HRU's outflow shares add to 1
  for (u in list(ue, uq)) {
    expect_equal(sum(u$unit_tab$area), 1)
    expect_equal(unname(rowSums(u$W_units) + u$W_river), rep(1, nrow(u$unit_tab)))
  }

  # Quantile classes are more even than equal-width ones
  cells_q <- tapply(uq$unit_tab$cells, uq$unit_tab$class, sum)
  cells_e <- tapply(ue$unit_tab$cells, ue$unit_tab$class, sum)
  expect_lt(sd(cells_q) / mean(cells_q), sd(cells_e) / mean(cells_e))

  expect_equal(names(uq$ti), "ti")
  expect_error(build_hrus(dem, ti_breaks = "log"))
})


# 2. Repeatable HRUs ------------------------------------------------------
test_that("build_hrus gives identical HRUs every time", {
  dem <- make_valley()
  a <- do.call(build_hrus, c(list(dem), hru_args))
  b <- do.call(build_hrus, c(list(dem), hru_args))

  expect_identical(a$unit_tab, b$unit_tab)
  expect_identical(a$W_units, b$W_units)

  # The user's random numbers are not affected
  set.seed(99); x1 <- runif(1)
  set.seed(99); invisible(do.call(build_hrus, c(list(dem), hru_args))); x2 <- runif(1)
  expect_equal(x1, x2)

  # channel_distance() is repeatable too
  expect_identical(terra::values(channel_distance(dem, a$river)),
                   terra::values(channel_distance(dem, a$river)))
})


# 3. Separate river cells --------------------------------------------------
test_that("separate_river leaves river cells out of the HRUs", {
  dem <- make_valley()
  uc <- do.call(build_hrus, c(list(dem), hru_args, separate_river = FALSE))  # river inside HRUs
  us <- do.call(build_hrus, c(list(dem), hru_args, separate_river = TRUE))   # river separate

  n_river <- sum(terra::values(us$river) == 1 & !is.na(terra::values(uc$unit)), na.rm = TRUE)
  n_all   <- sum(uc$unit_tab$cells)

  expect_gt(n_river, 0)
  expect_equal(sum(us$unit_tab$cells) + n_river, n_all)        # HRUs + river = whole catchment
  expect_equal(1 - sum(us$unit_tab$area), n_river / n_all)     # missing area = river share
  expect_lt(sum(us$unit_tab$area), 1)

  # Flow shares still add to 1, so no water is lost between HRUs
  expect_equal(unname(rowSums(us$W_units) + us$W_river), rep(1, nrow(us$unit_tab)))
})


# 4. Water balance with separate river cells -------------------------------
test_that("run_dynamic conserves water when river cells are separate", {
  dem  <- make_valley()
  us   <- do.call(build_hrus, c(list(dem), hru_args, separate_river = TRUE))
  rain <- c(rep(0, 5), rep(0.004, 6), rep(0, 40))             # one storm
  ETp  <- rep(0.0001, length(rain))

  out <- run_dynamic(rain = rain, ETp = ETp, unit_tab = us$unit_tab,
                     W_units = us$W_units, W_river = us$W_river,
                     S0 = 0.02, Sr0 = 0.01, SrMax = 0.02, m = 0.01,
                     lnTe = 2, td = 10, dt = 1)

  # rain in = ET out + flow out + storage gained (river cells hold no storage)
  n   <- nrow(out)
  hil <- sum(us$unit_tab$area)
  dS  <- (0.02 * hil - out$s[n]) + (0.01 * hil - out$srz[n]) + out$suz[n] + out$sur[n]
  bal <- sum(rain) - sum(out$ea) - sum(out$qtot) - dS
  expect_lt(abs(bal), 1e-10)

  # Rain on the river reaches the outlet in the same step
  expect_true(all(out$qof >= rain * (1 - hil) - 1e-15))
})

test_that("raw strict bands remove no flow between HRUs", {
  u  <- build_hrus(dem_test, band_method = "strict", n_band = NULL)
  W0 <- flow_shares(dem_test, u$unit, u$river)
  expect_equal(unname(W0$W_units), unname(u$W_units))    # enforce_order changed nothing
  expect_equal(unname(W0$W_river), unname(u$W_river))
})

test_that("n_band = NULL needs strict bands", {
  expect_error(build_hrus(dem_test, n_band = NULL), "strict")
})
