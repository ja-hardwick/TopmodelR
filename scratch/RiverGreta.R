library(tidyverse)
library(terra)

dem <- rast('/Users/jah/Documents/work/random/greta_inputs/RiverGreta.tif')
rain <- read_csv('/Users/jah/Documents/work/random/greta_inputs/rain.csv')
Q_obs <- read_csv('/Users/jah/Documents/work/random/greta_inputs/Q_obs.csv')

## The DEM
dem
res(dem)
global(is.na(dem), "sum")
ncell(dem)
plot(dem)

## Rain and flow
head(rain)
head(Q_obs)
range(rain$dateTime)
range(Q_obs$dateTime)


dat <- inner_join(rain, Q_obs, by = "dateTime")
nrow(dat)
range(dat$dateTime)

# Gaps in time?
table(diff(dat$dateTime))

# Convert to m per 15 minutes over the catchment
n_cells <- global(!is.na(dem), "sum")[1, 1]
area_m2 <- n_cells * prod(res(dem))
area_m2 / 1e6                                     # km², to compare with the gauge

dat <- dat %>%
  mutate(q_obs = Q_obs_cumsecs * 900 / area_m2,
         rain  = rain_mm / 1000)

# The sanity check that caught the Swale's area problem
years <- as.numeric(diff(range(dat$dateTime)), units = "days") / 365.25
sum(dat$rain)  * 1000 / years     # rain, mm per year
sum(dat$q_obs) * 1000 / years     # flow, mm per year

sum(is.na(dat$rain))
sum(is.na(dat$q_obs))

# When are they? First and last missing time for each
range(dat$dateTime[is.na(dat$rain)])
range(dat$dateTime[is.na(dat$q_obs)])

ok  <- !is.na(dat$rain) & !is.na(dat$q_obs)
gap <- c(TRUE, diff(dat$dateTime) != 15)          # TRUE wherever time jumps by more than 15 min

# A new stretch starts at any missing value or time jump
seg <- cumsum(!ok | gap)
seg[!ok] <- NA                                     # missing rows belong to no stretch

lens <- table(seg)
best <- as.numeric(names(lens)[which.max(lens)])
run  <- dat[seg %in% best, ]

range(run$dateTime)

nrow(run) / 96                                     # length in days

years <- nrow(run) * 0.25 / 24 / 365.25
sum(run$rain)  * 1000 / years     # rain, mm per year
sum(run$q_obs) * 1000 / years     # flow, mm per year

u <- build_units(dem)
nrow(u$unit_tab)

dt  <- 0.25
sub <- run[1:(30 * 96), ]

doy    <- yday(sub$dateTime)
hr     <- hour(sub$dateTime) + minute(sub$dateTime) / 60
season <- 0.5 * (1 - cos(2 * pi * (doy - 15) / 365.25))
ETp    <- 0.00032 * season * pmax(0, sin(2 * pi * (hr - 6) / 24)) * dt

out_g <- run_dynamic(rain = sub$rain, ETp = ETp, unit_tab = u$unit_tab,
                     W_units = u$W_units, W_river = u$W_river,
                     S0 = 0.05, Sr0 = 0.01, SrMax = 0.05,
                     m = 0.02, lnTe = 2, td = 20, dt = dt)

sum(is.na(out_g$qtot))

plot(sub$dateTime, sub$q_obs / dt * 1000, type = "l", col = "grey40",
     xlab = "", ylab = "Flow (mm/h)")
lines(sub$dateTime, out_g$qtot / dt * 1000, col = "blue")
legend("topright", c("Observed", "Dynamic model"), col = c("grey40", "blue"), lty = 1)

nse(sub$q_obs, out_g$qtot)

to_cumecs <- function(q, area_m2, dt) q * area_m2 / (dt * 3600)

plot(sub$dateTime, sub$Q_obs_cumsecs, type = "l", col = "grey40",
     xlab = "", ylab = expression(Flow~(m^3/s)))
lines(sub$dateTime, to_cumecs(out_g$qtot, area_m2, dt), col = "blue")
legend("topright", c("Observed", "Dynamic model"), col = c("grey40", "blue"), lty = 1)

# calibration example -----------------------------------------------------
set.seed(1)
n_runs <- 100
score  <- (3 * 96 + 1):nrow(sub)                 # score from day 4 onwards

pars <- data.frame(
  m     = runif(n_runs, 0.005, 0.06),
  lnTe  = runif(n_runs, -5, 5),
  SrMax = runif(n_runs, 0.005, 0.1),
  td    = exp(runif(n_runs, log(1), log(100))),   # spread evenly on a log scale
  S0    = runif(n_runs, 0.005, 0.08),
  nse   = NA
)

for (i in seq_len(n_runs)) {
  out_i <- tryCatch(
    run_dynamic(rain = sub$rain, ETp = ETp, unit_tab = u$unit_tab,
                W_units = u$W_units, W_river = u$W_river,
                S0 = pars$S0[i], Sr0 = 0.01, SrMax = pars$SrMax[i],
                m = pars$m[i], lnTe = pars$lnTe[i], td = pars$td[i], dt = dt),
    error = function(e) NULL)
  if (!is.null(out_i) && !anyNA(out_i$qtot)) {
    pars$nse[i] <- nse(sub$q_obs[score], out_i$qtot[score])
  }
  cat(i, "")                                      # progress
}

pars <- pars[order(-pars$nse), ]
head(pars, 5)

b <- pars[1, ]
out_b <- run_dynamic(rain = sub$rain, ETp = ETp, unit_tab = u$unit_tab,
                     W_units = u$W_units, W_river = u$W_river,
                     S0 = b$S0, Sr0 = 0.01, SrMax = b$SrMax,
                     m = b$m, lnTe = b$lnTe, td = b$td, dt = dt)

plot(sub$dateTime, sub$q_obs / dt * 1000, type = "l", col = "grey40",
     xlab = "", ylab = "Flow (mm/h)")
lines(sub$dateTime, out_b$qtot / dt * 1000, col = "blue")
legend("topright", c("Observed", "Best of 100"), col = c("grey40", "blue"), lty = 1)

to_cumecs <- function(q, area_m2, dt) q * area_m2 / (dt * 3600)

plot(sub$dateTime, sub$Q_obs_cumsecs, type = "l", col = "grey40",
     xlab = "", ylab = expression(Flow~(m^3/s)))
lines(sub$dateTime, to_cumecs(out_b$qtot, area_m2, dt), col = "blue")
legend("topright", c("Observed", "Calibrated model"), col = c("grey40", "blue"), lty = 1)


