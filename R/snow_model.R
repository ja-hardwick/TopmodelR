#' Run a degree-day snow model on elevation bands
#'
#' Runs [snow_step()] through time on each elevation band from
#' [snow_bands()], with the temperature adjusted to each band's elevation, and
#' shares each band's liquid water (rain + melt) to the HRUs and the river.
#' Run it before [run_dynamic()] and pass `liquid_hru` as its rain. Nothing in
#' the soil or flow feeds back to the snow, so running it first gives the same
#' result as running it inside the model.
#'
#' @param P Precipitation (m per step), one value per time step.
#' @param temp Air temperature (deg C) at elevation `z_ref`, one value per step.
#' @param bands Elevation bands from [snow_bands()].
#' @param z_ref Elevation (m) that `temp` represents.
#' @param lapse Change in temperature with height (deg C per m); -0.0065 is
#'   -0.65 deg C per 100 m.
#' @param Tt,TTI,Tm,DDF Snow parameters, as in [snow_step()].
#' @param swe0 Snowpack at the start (m water equivalent); one value, or one
#'   per band.
#' @param dt Time step (hours).
#' @return A list:
#'   * `liquid_hru`: matrix, one row per time step and one column per HRU:
#'     liquid water reaching the ground (m per step). Pass this as `rain` to
#'     [run_dynamic()].
#'   * `liquid_river`: liquid water on the river cells (m per step).
#'   * `liquid_band`, `swe_band`: liquid water and snowpack for each band.
#'   * `swe`, `melt`, `snowfall`: catchment means (m, and m per step).
#'   * `swe0`: catchment-mean snowpack at the start (m).
#'   * `precip`: catchment-mean precipitation after the snowfall correction
#'     (m per step); use it for water balances when `scf` isn't 1.
#' @details The snow is a degree-day (temperature-index) model in the style
#'   of HBV: a rain-snow threshold with a linear transition, a snowfall
#'   correction for gauge undercatch, and elevation zones with a temperature
#'   lapse rate (see [snow_step()] for references). Not included: energy
#'   balance, liquid water held in the pack, refreezing, sublimation, wind
#'   redistribution, patchy snow within a band, frozen ground, and any
#'   increase of precipitation with height.
#'
#'   `swe0` defaults to no snow, which suits runs starting in autumn. For runs
#'   starting in winter, give a starting snowpack or allow a warm-up.
#' @export
snow_model <- function(P, temp, bands, z_ref, lapse = -0.0065,
                       Tt = 0, TTI = 2, Tm = 0, DDF = 0.003, scf = 1,
                       swe0 = 0, dt = 1) {
  n_steps <- length(P)
  if (length(temp) != n_steps) stop("`P` and `temp` need one value per time step")
  if (anyNA(P) || anyNA(temp)) stop("`P` and `temp` can't contain NA")
  nb    <- length(bands$z)
  T_off <- lapse * (bands$z - z_ref)                 # temperature shift of each band

  swe    <- rep(swe0, length.out = nb)
  liquid <- matrix(0, n_steps, nb)
  swe_b  <- matrix(0, n_steps, nb)
  melt   <- matrix(0, n_steps, nb)
  snowf  <- matrix(0, n_steps, nb)
  rainb  <- matrix(0, n_steps, nb)

  for (t in seq_len(n_steps)) {
    s <- snow_step(swe, P[t], temp[t] + T_off, Tt = Tt, TTI = TTI, Tm = Tm,
                   DDF = DDF, scf = scf, dt = dt)
    swe         <- s$swe
    liquid[t, ] <- s$liquid
    swe_b[t, ]  <- swe
    melt[t, ]   <- s$melt
    snowf[t, ]  <- s$snowfall
    rainb[t, ]  <- s$rain
  }

  list(liquid_hru   = liquid %*% t(bands$F),             # time x HRU
       liquid_river = as.vector(liquid %*% bands$F_river),
       liquid_band  = liquid,
       swe_band     = swe_b,
       swe          = as.vector(swe_b %*% bands$area),   # catchment-mean snowpack
       melt         = as.vector(melt %*% bands$area),
       snowfall     = as.vector(snowf %*% bands$area),   # after the correction
       precip       = as.vector((rainb + snowf) %*% bands$area),   # rain + corrected snow
       swe0         = sum(rep(swe0, length.out = nb) * bands$area))
}
