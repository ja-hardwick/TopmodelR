#' Saturation vapour pressure
#'
#' The most water vapour air can hold at a given temperature. FAO-56
#' equation 11 (Allen et al., 1998).
#'
#' @param T Air temperature (deg C).
#' @return Saturation vapour pressure (kPa).
#' @noRd
sat_vp <- function(T) {
  0.6108 * exp(17.27 * T / (T + 237.3))
}

#' Extraterrestrial radiation
#'
#' Daily solar radiation at the top of the atmosphere, from the day of the
#' year and latitude. FAO-56 equations 21-25 (Allen et al., 1998).
#'
#' @param doy Day of the year (1-366).
#' @param lat Latitude (decimal degrees, negative in the southern hemisphere).
#' @return Extraterrestrial radiation (MJ m-2 day-1).
#' @noRd
ra_extra <- function(doy, lat) {
  phi   <- lat * pi / 180                                  # latitude in radians
  dr    <- 1 + 0.033 * cos(2 * pi * doy / 365)             # Earth-Sun distance factor
  delta <- 0.409 * sin(2 * pi * doy / 365 - 1.39)          # solar declination
  ws    <- acos(pmin(pmax(-tan(phi) * tan(delta), -1), 1)) # sunset hour angle
  (24 * 60 / pi) * 0.0820 * dr *
    (ws * sin(phi) * sin(delta) + cos(phi) * cos(delta) * sin(ws))
}

#' Oudin potential evapotranspiration
#'
#' Daily potential evapotranspiration from mean air temperature and
#' extraterrestrial radiation (Oudin et al., 2005). Zero when the mean
#' temperature is at or below -5 deg C.
#'
#' @param tmean Mean daily air temperature (deg C).
#' @param doy Day of the year (1-366).
#' @param lat Latitude (decimal degrees).
#' @return Potential evapotranspiration (mm per day).
#' @noRd
etp_oudin_day <- function(tmean, doy, lat) {
  Ra <- ra_extra(doy, lat)                     # MJ m-2 day-1
  pmax(0, Ra / 2.45 * (tmean + 5) / 100)       # 2.45 MJ evaporates 1 kg (1 mm over 1 m2)
}

#' FAO-56 Penman-Monteith reference evapotranspiration
#'
#' Daily reference evapotranspiration from maximum and minimum temperature
#' and wind speed (Allen et al., 1998). Missing humidity and radiation are
#' estimated as FAO-56 recommends: the dew point is taken as the minimum
#' temperature, and solar radiation comes from the daily temperature range
#' (Hargreaves).
#'
#' @param tmax,tmin Maximum and minimum daily air temperature (deg C).
#' @param wind Mean daily wind speed (m/s), measured at `wind_height`.
#' @param doy Day of the year (1-366).
#' @param lat Latitude (decimal degrees).
#' @param elev Elevation (m above sea level).
#' @param wind_height Height of the wind measurement (m).
#' @param krs Radiation adjustment: 0.16 inland, 0.19 near the coast.
#' @return Reference evapotranspiration (mm per day).
#' @noRd
etp_pm_day <- function(tmax, tmin, wind, doy, lat, elev,
                       wind_height = 2, krs = 0.16) {
  tmean <- (tmax + tmin) / 2

  # Wind speed at 2 m (eq. 47)
  u2 <- wind * 4.87 / log(67.8 * wind_height - 5.42)

  # Vapour pressures (kPa): saturation (eq. 12) and actual, dew point = tmin (eq. 48)
  es <- (sat_vp(tmax) + sat_vp(tmin)) / 2
  ea <- sat_vp(tmin)

  # Slope of the vapour pressure curve (eq. 13) and psychrometric constant (eqs. 7-8)
  delta <- 4098 * sat_vp(tmean) / (tmean + 237.3)^2
  P     <- 101.3 * ((293 - 0.0065 * elev) / 293)^5.26
  gamma <- 0.000665 * P

  # Radiation (MJ m-2 day-1)
  Ra  <- ra_extra(doy, lat)
  Rs  <- krs * sqrt(pmax(tmax - tmin, 0)) * Ra                # solar, from temperature range (eq. 50)
  Rso <- (0.75 + 2e-5 * elev) * Ra                            # clear-sky solar (eq. 37)
  Rns <- (1 - 0.23) * Rs                                      # net shortwave, grass albedo 0.23 (eq. 38)
  Rnl <- 4.903e-9 * ((tmax + 273.16)^4 + (tmin + 273.16)^4) / 2 *
    (0.34 - 0.14 * sqrt(ea)) * (1.35 * pmin(Rs / Rso, 1) - 0.35)   # net longwave (eq. 39)
  Rn  <- Rns - Rnl

  # Penman-Monteith (eq. 6), with soil heat flux G = 0 for daily steps
  et0 <- (0.408 * delta * Rn + gamma * 900 / (tmean + 273) * u2 * (es - ea)) /
    (delta + gamma * (1 + 0.34 * u2))
  pmax(0, et0)
}

#' Day length
#'
#' Sunrise and sunset in solar time (noon = 12), from the day of the year
#' and latitude. FAO-56 equations 24, 25 and 34 (Allen et al., 1998).
#'
#' @param date Dates.
#' @param lat Latitude (decimal degrees, negative in the southern hemisphere).
#' @return A data frame with `sunrise`, `sunset` (solar hours) and `hours`
#'   (day length).
#' @noRd
day_length <- function(date, lat) {
  J   <- as.numeric(format(date, "%j"))
  phi <- lat * pi / 180
  dec <- 0.409 * sin(2 * pi * J / 365 - 1.39)
  ws  <- acos(pmin(1, pmax(-1, -tan(phi) * tan(dec))))   # clamp: polar day / night
  N   <- 24 * ws / pi
  data.frame(sunrise = 12 - N / 2, sunset = 12 + N / 2, hours = N)
}

#' Spread daily ETp over the model's time steps
#'
#' Shares each day's total between that day's time steps with a sine curve
#' that is zero before sunrise and after sunset and peaks at solar noon, so
#' the steps of each day add up to exactly the daily total. Day length comes
#' from the date and latitude, so it changes with the season. On days with
#' no daylight (polar night) the total is spread evenly. Days with a single
#' time step (daily models) get the whole total.
#'
#' @param daily_mm Daily ETp (mm per day), one value per `date`.
#' @param date Dates of `daily_mm`.
#' @param time The model's time steps (date-times).
#' @param lat Latitude (decimal degrees).
#' @return ETp for each time step (m per time step).
#' @noRd
spread_daily <- function(daily_mm, date, time, lat) {
  dt  <- as.numeric(difftime(time[2], time[1], units = "hours"))
  hr  <- as.numeric(format(time, "%H")) + as.numeric(format(time, "%M")) / 60 + dt / 2
  day <- as.Date(format(time, "%Y-%m-%d"))           # each step's date, in its own time zone
  i   <- match(day, date)
  if (anyNA(i)) stop("`time` has days that are not in `date`")

  sun <- day_length(date, lat)[i, ]
  w   <- ifelse(hr > sun$sunrise & hr < sun$sunset,
                sin(pi * (hr - sun$sunrise) / (sun$sunset - sun$sunrise)), 0)

  tot <- stats::ave(w, day, FUN = sum)
  n   <- stats::ave(w, day, FUN = length)
  w   <- ifelse(tot > 0, w / tot, 1 / n)             # polar night: spread evenly
  daily_mm[i] * w / 1000                             # mm per day -> m per step
}
