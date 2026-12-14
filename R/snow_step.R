#' Snow for one time step: degree-day snowpack
#'
#' Splits precipitation into rain and snow by air temperature, adds snowfall
#' to the snowpack, and melts it at a rate proportional to the temperature
#' above `Tm` (the degree-day method, as in HBV). Works on any number of
#' stores at once (for example one per elevation band).
#'
#' @param swe Snowpack at the start of the step, as water equivalent (m).
#' @param P Precipitation during the step (m).
#' @param temp Air temperature (deg C); one value, or one per store.
#' @param Tt Temperature at the middle of the rain-snow transition (deg C).
#' @param TTI Width of the transition (deg C): all snow below `Tt - TTI/2`,
#'   all rain above `Tt + TTI/2`, a linear mix in between. `0` gives a sharp
#'   threshold at `Tt`.
#' @param Tm Temperature above which snow melts (deg C).
#' @param DDF Degree-day factor (m per deg C per day). 0.003 is 3 mm/deg C/day;
#'   typical values are 0.002-0.006.
#' @param dt Time step (hours).
#' @return A list: `swe` (snowpack at the end of the step, m), `rain`,
#'   `snowfall`, `melt` and `liquid` (rain + melt), all in m per step.
#' @export
snow_step <- function(swe, P, temp, Tt = 0, TTI = 2, Tm = 0, DDF = 0.003, dt = 1) {
  n    <- max(length(swe), length(temp))
  swe  <- rep(swe,  length.out = n)
  temp <- rep(temp, length.out = n)
  P    <- rep(P,    length.out = n)
  if (any(P < 0, na.rm = TRUE)) stop("`P` can't be negative")
  if (TTI < 0 || DDF < 0) stop("`TTI` and `DDF` can't be negative")

  # Rain or snow
  if (TTI > 0) {
    f_snow <- pmin(1, pmax(0, (Tt + TTI / 2 - temp) / TTI))
  } else {
    f_snow <- as.numeric(temp <= Tt)
  }
  snowfall <- P * f_snow
  rain     <- P - snowfall

  # Accumulate, then melt (never more than the pack)
  pack <- swe + snowfall
  melt <- pmin(pack, DDF * dt / 24 * pmax(0, temp - Tm))

  list(swe = pack - melt, rain = rain, snowfall = snowfall, melt = melt,
       liquid = rain + melt)
}
