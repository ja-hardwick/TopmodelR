test_that("dynamic model conserves water", {
  unit_tab <- data.frame(area = c(0.6, 0.4), tanb = c(0.1, 0.05), L = c(200, 100))
  W_units  <- matrix(c(0, 1,
                       0, 0), nrow = 2, byrow = TRUE)   # unit 1 drains to unit 2
  W_river  <- c(0, 1)                                    # unit 2 drains to the river

  rain <- c(0, 0.005, 0.01, 0.002, 0, 0, 0, 0)
  ETp  <- rep(0.0001, 8)

  out <- run_dynamic(rain = rain, ETp = ETp, unit_tab = unit_tab,
                     W_units = W_units, W_river = W_river,
                     S0 = 0.02, Sr0 = 0.01, SrMax = 0.04,
                     m = 0.03, lnTe = 2, td = 50, dt = 1, k0 = 0.004)

  expect_equal(sum(rain) - sum(out$qtot) - sum(out$ea),
               (0.02 - tail(out$s, 1)) + (0.01 - tail(out$srz, 1)) +
                 tail(out$suz, 1) + tail(out$sur, 1))
})

test_that("water balance holds with parameters per HRU", {
  unit_tab <- data.frame(area = c(0.6, 0.4), tanb = c(0.1, 0.05), L = c(200, 100))
  W_units  <- matrix(c(0, 1, 0, 0), nrow = 2, byrow = TRUE)
  W_river  <- c(0, 1)
  rain <- c(0, 0.005, 0.01, 0.002, 0, 0, 0, 0)
  ETp  <- rep(0.0001, 8)

  out <- run_dynamic(rain = rain, ETp = ETp, unit_tab = unit_tab,
                     W_units = W_units, W_river = W_river,
                     S0 = 0.02, Sr0 = 0.01, SrMax = c(0.01, 0.05),
                     m = c(0.003, 0.02), lnTe = c(1, 3), td = c(10, 50),
                     dt = 1, k0 = c(Inf, 0.004))

  expect_equal(sum(rain) - sum(out$qtot) - sum(out$ea),
               (0.02 - tail(out$s, 1)) + (0.01 - tail(out$srz, 1)) +
                 tail(out$suz, 1) + tail(out$sur, 1))
})

test_that("run_dynamic keeps per-HRU states on request", {
  unit_tab <- data.frame(unit = 1:2, area = c(0.5, 0.5),
                         tanb = c(0.1, 0.05), L = c(100, 100), index = c(6, 8))
  W_units  <- matrix(c(0, 1, 0, 0), nrow = 2, byrow = TRUE)
  W_river  <- c(0, 1)
  rain <- c(rep(0, 5), rep(0.005, 5), rep(0, 20))       # a storm in the middle

  args <- list(rain = rain, ETp = rep(0.0001, 30), unit_tab = unit_tab,
               W_units = W_units, W_river = W_river, S0 = 0.02, Sr0 = 0.01,
               SrMax = 0.05, m = 0.01, lnTe = 2, td = 10, dt = 1)

  out <- do.call(run_dynamic, c(args, keep_hru = TRUE))
  h   <- hru_states(out)

  expect_named(h, c("S", "Srz", "Suz", "Sc"))
  expect_equal(dim(h$S), c(30, 2))                      # time steps x HRUs

  # HRU states add up to the catchment totals
  expect_equal(as.vector(h$S   %*% unit_tab$area), out$s)
  expect_equal(as.vector(h$Srz %*% unit_tab$area), out$srz)
  expect_equal(as.vector(h$Suz %*% unit_tab$area), out$suz)

  # off by default
  out2 <- do.call(run_dynamic, args)
  expect_null(attr(out2, "hru"))
  expect_error(hru_states(out2), "keep_hru")
  expect_equal(out2$q, out$q)                           # keeping states changes nothing else
})

# Profiles ------------------------------------------------------------------

# A chain of three HRUs: 1 drains to 2, 2 to 3, 3 to the river
chain <- list(
  unit_tab = data.frame(unit = 1:3, area = c(0.2, 0.3, 0.5),
                        tanb = c(0.2, 0.1, 0.05), L = c(50, 60, 80)),
  W_units  = matrix(c(0, 1, 0,
                      0, 0, 1,
                      0, 0, 0), 3, 3, byrow = TRUE),
  W_river  = c(0, 0, 1)
)
rain_c <- c(rep(0.005, 24), rep(0, 480))    # a wet day, then 20 dry days (m/h)

run_chain <- function(...) {
  run_dynamic(rain = rain_c, ETp = rep(1e-4, length(rain_c)),
              unit_tab = chain$unit_tab, W_units = chain$W_units, W_river = chain$W_river,
              S0 = 0.05, Sr0 = 0, SrMax = 0.05, m = 0.01, lnTe = 0, td = 10, dt = 1, ...)
}

profiles <- list(exponential = list(),
                 power       = list(profile = "power", Dmax = 0.1, n = 2),
                 bounded     = list(profile = "bounded", Dmax = 0.1),
                 double      = list(profile = "double", m2 = 0.05, share = 0.7))

for (nm in names(profiles)) {
  test_that(paste("water balance closes with the", nm, "profile"), {
    out   <- do.call(run_chain, profiles[[nm]])
    store <- -out$s - out$srz + out$suz + out$sur    # water held (deficits count negative)
    n     <- nrow(out)
    rain_in  <- sum(rain_c[-1])
    lost     <- sum(out$qtot[-1]) + sum(out$ea[-1])
    expect_equal(rain_in - lost, store[n] - store[1], tolerance = 1e-8)
  })
}

test_that("no HRU dries past Dmax", {
  for (nm in c("power", "bounded")) {
    out <- do.call(run_chain, c(profiles[[nm]], keep_hru = TRUE))
    S   <- attr(out, "hru")$S
    expect_true(all(S <= 0.1 + 1e-9), info = nm)
  }
})

test_that("a starting deficit deeper than Dmax is capped", {
  out <- run_chain(profile = "bounded", Dmax = 0.03, keep_hru = TRUE)
  expect_true(all(attr(out, "hru")$S <= 0.03 + 1e-9))
})

test_that("profile settings are checked", {
  expect_error(run_chain(profile = "power"), "needs `Dmax`")
  expect_error(run_chain(profile = "double"), "needs `m2`")
  expect_error(run_chain(profile = "linear"))
})

# Recessions against exact solutions -----------------------------------------

# One HRU draining straight to the river, starting full, no rain or ET
one <- list(unit_tab = data.frame(unit = 1, area = 1, tanb = 0.1, L = 50),
            W_units = matrix(0, 1, 1), W_river = 1)
hrs <- 1:300
a   <- exp(0) * 0.1 / 50                        # drainage rate when full (m/h)

recess <- function(...) {
  run_dynamic(rain = rep(0, length(hrs)), ETp = rep(0, length(hrs)),
              unit_tab = one$unit_tab, W_units = one$W_units, W_river = one$W_river,
              S0 = 0, Sr0 = 0, SrMax = 0.05, m = 0.01, lnTe = 0, td = 10, dt = 1, ...)$s
}

test_that("exponential recession matches the exact solution", {
  expect_equal(recess(), 0.01 * log(1 + a * hrs / 0.01), tolerance = 1e-10)
})

test_that("power recession (n = 1) matches the exact solution", {
  expect_equal(recess(profile = "power", Dmax = 0.1, n = 1),
               0.1 * (1 - exp(-a * hrs / 0.1)), tolerance = 1e-3)
})

test_that("power recession (n = 2) matches the exact solution", {
  expect_equal(recess(profile = "power", Dmax = 0.1, n = 2),
               0.1 * (1 - 1 / (1 + a * hrs / 0.1)), tolerance = 1e-3)
})

test_that("bounded recession matches the exact solution", {
  cc <- exp(-0.03 / 0.01); b <- 1 - cc
  exact <- 0.01 * log(1 / cc + (1 - 1 / cc) * exp(-a * cc / (b * 0.01) * hrs))
  expect_equal(recess(profile = "bounded", Dmax = 0.03), exact, tolerance = 1e-10)
})

test_that("bounded and power recessions approach Dmax and never refill", {
  S_b <- recess(profile = "bounded", Dmax = 0.03)
  S_p <- recess(profile = "power", Dmax = 0.03, n = 1)
  expect_lt(0.03 - tail(S_p, 1), 1e-4)        # power: within 0.1 mm of Dmax
  expect_true(all(S_b < 0.03))                # bounded: approaches, never passes
  expect_true(all(diff(S_b) >= 0))            # neither refills without rain
  expect_true(all(diff(S_p) >= 0))
})

test_that("water_balance() closes with a canopy, and works without one", {
  out <- run_chain(interception = "store", cover = c(0.3, 0.8, 0), Scmax = 0.0015, Kc = 2)
  wb  <- water_balance(out, rain_c)
  expect_gt(wb["interception"], 0)
  expect_lt(abs(wb["error"]), 1e-10)

  old <- run_chain()[, c("qb", "qof", "qtot", "ea", "s", "srz", "suz", "sur", "q")]
  expect_lt(abs(water_balance(old, rain_c)["error"]), 1e-10)   # older output, no ec or sc
})

# Canopy -----------------------------------------------------------------------

test_that("interception = 'none' leaves results unchanged", {
  a <- run_chain()
  b <- run_chain(interception = "none", cover = 0.7, Scmax = 0.002)
  expect_equal(a$q, b$q)
  expect_true(all(b$ec == 0))
})

test_that("Scmax = 0 gives the same flow as no interception", {
  expect_equal(run_chain(interception = "store", Scmax = 0)$q, run_chain()$q)
})

test_that("water balance closes with each interception option", {
  opts <- list(fraction = list(interception = "fraction", int_frac = 0.2),
               store    = list(interception = "store", cover = c(0.3, 0.8, 0),
                               Scmax = 0.0015, Kc = 2))
  for (nm in names(opts)) {
    out   <- do.call(run_chain, opts[[nm]])
    store <- -out$s - out$srz + out$suz + out$sur + out$sc
    n     <- nrow(out)
    lost  <- sum(out$qtot[-1]) + sum(out$ea[-1]) + sum(out$ec[-1])
    expect_equal(sum(rain_c[-1]) - lost, store[n] - store[1], tolerance = 1e-8, info = nm)
  }
})

test_that("fraction removes exactly int_frac of the rain", {
  out <- run_chain(interception = "fraction", int_frac = 0.25)
  expect_equal(sum(out$ec), 0.25 * sum(rain_c))
})

test_that("canopy storage never exceeds Scmax per unit ground area", {
  out <- run_chain(interception = "store", cover = 0.5, Scmax = 0.001, keep_hru = TRUE)
  expect_true(all(attr(out, "hru")$Sc <= 0.001 + 1e-12))
})

test_that("store options are checked", {
  expect_error(run_chain(interception = "store"), "needs `Scmax`")
  expect_error(run_chain(interception = "store", Scmax = 0.001, Eo = 1:3), "one value per time step")
})

test_that("plot_et() shows interception when there is a canopy", {
  out <- run_chain(interception = "store", cover = 0.7, Scmax = 0.0015, Kc = 2)
  p   <- plot_et(out, rep(1e-4, nrow(out)), type = "cumulative")
  expect_s3_class(p, "ggplot")
  expect_setequal(levels(p$data$what),
                  c("Potential", "Transpiration", "Interception", "Total actual"))
})

test_that("plot_water_balance() shows interception when there is a canopy", {
  out <- run_chain(interception = "store", cover = 0.7, Scmax = 0.0015, Kc = 2)
  p   <- plot_water_balance(out, rain_c)
  expect_true("Interception" %in% levels(p$data$part))
  expect_false("Interception" %in% levels(plot_water_balance(run_chain(), rain_c)$data$part))
})

test_that("surface = 'store' conserves water", {
  h   <- mini_hill()
  out <- do.call(run_dynamic, c(mini_args(h), surface = "store", vsf = 200))
  wb  <- water_balance(out, rain = h$rain)
  expect_lt(abs(wb[["error"]]), 1e-12)
})


test_that("surface = 'store' with vsf = Inf matches 'instant'", {
  h <- mini_hill()
  a <- do.call(run_dynamic, c(mini_args(h), surface = "store", vsf = Inf))
  b <- do.call(run_dynamic, c(mini_args(h), surface = "instant"))
  expect_equal(a$q, b$q)
})

test_that("a slower surface speed delays the flow but keeps the volume", {
  h    <- mini_hill()
  fast <- do.call(run_dynamic, c(mini_args(h), surface = "store", vsf = 2000))
  slow <- do.call(run_dynamic, c(mini_args(h), surface = "store", vsf = 20))
  expect_gt(which.max(slow$q), which.max(fast$q) - 1)          # peak no earlier
  expect_lt(max(slow$q), max(fast$q))                          # and lower
  expect_equal(sum(slow$q) + water_balance(slow, rain = h$rain)[["storage"]],
               sum(fast$q) + water_balance(fast, rain = h$rain)[["storage"]],
               tolerance = 0.01)
})

test_that("surface = 'store' needs vsf", {
  h <- mini_hill()
  expect_error(do.call(run_dynamic, c(mini_args(h), surface = "store")), "vsf")
})

test_that("rain as a matrix of identical columns matches rain as a vector", {
  h <- mini_hill()
  a <- do.call(run_dynamic, mini_args(h))
  args <- mini_args(h)
  args$rain <- matrix(h$rain, nrow = length(h$rain), ncol = 3)
  b <- do.call(run_dynamic, args)
  expect_equal(a$q, b$q)
})

test_that("different rain per HRU conserves water", {
  h <- mini_hill()
  args <- mini_args(h)
  args$rain <- cbind(h$rain * 0.5, h$rain, h$rain * 1.5)      # wetter downslope
  args$rain_river <- h$rain * 2
  out <- do.call(run_dynamic, c(args, surface = "store", vsf = 200))
  area <- h$unit_tab$area
  total <- as.vector(args$rain %*% area) + args$rain_river * (1 - sum(area))
  wb <- water_balance(out, rain = total)
  expect_lt(abs(wb[["error"]]), 1e-12)
})

test_that("rain matrix needs one column per HRU", {
  h <- mini_hill()
  args <- mini_args(h)
  args$rain <- matrix(h$rain, nrow = length(h$rain), ncol = 2)
  expect_error(do.call(run_dynamic, args), "one column per HRU")
})
