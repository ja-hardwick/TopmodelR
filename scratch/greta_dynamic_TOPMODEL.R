library(terra)
library(lubridate)
devtools::load_all()

## Catchment, built once
dem   <- breach_dem(rast(system.file("extdata", "greta_dem.tif", package = "topmodelR")))
u     <- build_hrus(dem)
cd    <- values(channel_distance(dem, u$river))
area  <- global(!is.na(dem), "sum")[1, 1] * prod(res(dem))

## A period's inputs, in metres per hour
prep <- function(from, to) {
  w <- greta[greta$dateTime >= as.POSIXct(from, tz = "UTC") &
               greta$dateTime <  as.POSIXct(to,   tz = "UTC"), ]
  doy    <- yday(w$dateTime)
  hr     <- hour(w$dateTime)
  season <- 0.5 * (1 - cos(2 * pi * (doy - 15) / 365.25))
  list(time  = w$dateTime,
       rain  = w$rain_mm / 1000,
       qobs  = w$q_m3s * 3600 / area,
       ETp   = 0.00032 * season * pmax(0, sin(2 * pi * (hr - 6) / 24)),
       score = which(w$dateTime >= as.POSIXct(from, tz = "UTC") + days(30)))   # skip the warm-up month
}

cal <- prep("2003-09-01", "2004-04-01")
val <- prep("2005-09-01", "2006-04-01")

length(cal$rain); length(cal$score)

## Run the model for one parameter set on one period, and score it
run_greta <- function(p, d) {
  out <- run_dynamic(rain = d$rain, ETp = d$ETp, unit_tab = u$unit_tab,
                     W_units = u$W_units, W_river = u$W_river,
                     S0 = p$S0, Sr0 = 0.01, SrMax = p$SrMax,
                     m = p$m, lnTe = p$lnTe, td = p$td, dt = 1,
                     h = make_h(cd, vr = p$vr, dt = 1))
  list(out = out, nse = nse(d$qobs[d$score], out$q[d$score]))
}

## How long does one run take?
p_test <- data.frame(m = 0.006, lnTe = 4, SrMax = 0.05, td = 19, S0 = 0.024, vr = 7200)
system.time(r <- run_greta(p_test, cal))
r$nse

set.seed(42)
n_runs <- 300
logu <- function(n, lo, hi) exp(runif(n, log(lo), log(hi)))

pars <- data.frame(
  m     = logu(n_runs, 0.001, 0.05),
  lnTe  = runif(n_runs, -2, 6),
  SrMax = logu(n_runs, 0.005, 0.1),
  td    = logu(n_runs, 1, 100),
  S0    = runif(n_runs, 0.005, 0.1),
  vr    = logu(n_runs, 1800, 36000),
  nse   = NA
)

for (i in seq_len(n_runs)) {
  r <- tryCatch(run_greta(pars[i, ], cal), error = function(e) NULL)
  if (!is.null(r) && !anyNA(r$out$q)) pars$nse[i] <- r$nse
  cat(i, "")
}

pars <- pars[order(-pars$nse), ]
saveRDS(pars, "scratch/greta_cal_dynamic.rds")
head(pars, 10)

top <- pars[1:10, ]
top$nse_val <- sapply(seq_len(nrow(top)), function(i) run_greta(top[i, ], val)$nse)
top[, c("m", "vr", "nse", "nse_val")]

par(mfrow = c(2, 1))
for (d in list(cal, val)) {
  r <- run_greta(top[1, ], d)
  plot(d$time[d$score], d$qobs[d$score] * 1000, type = "l", col = "grey40",
       xlab = "", ylab = "Flow (mm/h)",
       main = paste("NSE =", round(r$nse, 2)))
  lines(d$time[d$score], r$out$q[d$score] * 1000, col = "blue")
}
par(mfrow = c(1, 1))
