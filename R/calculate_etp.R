#' Calculate potential evapotranspiration for the models
#'
#' Turns daily weather into potential evapotranspiration (ETp), ready to
#' pass to [run_dynamic()] or [run_topmodel()]. Two methods:
#'
#' * `"Oudin"` needs only temperature (Oudin et al., 2005).
#' * `"Penman_Monteith"` also uses wind speed (FAO-56, Allen et al., 1998).
#'   Humidity and solar radiation are estimated from the temperatures, as
#'   FAO-56 recommends when they are not measured.
#'
#' Give `time` (the model's time steps) to spread each day's total over
#' that day's steps: zero at night, peaking at midday. Without `time`, you
#' get one value per day.
#'
#' @param method `"oudin"` or `"penman_monteith"`.
#' @param tmax,tmin Daily maximum and minimum air temperature (deg C).
#' @param date Dates of the weather data (class `Date`), one per value.
#' @param lat Latitude of the catchment (decimal degrees).
#' @param wind Daily mean wind speed (m/s), for `"penman_monteith"`.
#' @param elev Elevation of the catchment (m), for `"penman_monteith"`.
#' @param time Optional model time steps (date-times), to spread daily ETp.
#' @param wind_height Height of the wind measurement (m); 10 m is common
#'   at weather stations.
#' @param krs Radiation adjustment for `"penman_monteith"`: 0.16 inland,
#'   0.19 near the coast.
#'
#' @return ETp in metres per time step: one value per step of `time`, or
#'   one per day if `time` is not given.
#'
#' @references
#' Allen, R. G., Pereira, L. S., Raes, D. and Smith, M. (1998). Crop
#'   evapotranspiration: guidelines for computing crop water requirements.
#'   FAO Irrigation and Drainage Paper 56. FAO, Rome.
#'
#' Oudin, L. et al. (2005). Which potential evapotranspiration input for a
#'   lumped rainfall-runoff model? *Journal of Hydrology*, 303, 290-306.
#'
#' @examples
#' date <- seq(as.Date("2005-07-01"), by = "day", length.out = 3)
#' tmax <- c(21, 23, 19); tmin <- c(11, 13, 10); wind <- c(3, 2, 5)
#'
#' # One value per day (m per day)
#' calculate_etp("oudin", tmax, tmin, date, lat = 54.5)
#' calculate_etp("penman_monteith", tmax, tmin, date, lat = 54.5,
#'               wind = wind, elev = 400)
#'
#' # Hourly, ready for run_dynamic()
#' time <- seq(as.POSIXct("2005-07-01", tz = "UTC"), by = "hour", length.out = 72)
#' ETp  <- calculate_etp("oudin", tmax, tmin, date, lat = 54.5, time = time)
#'
#' @export
calculate_etp <- function(method = c("oudin", "penman_monteith"),
                          tmax, tmin, date, lat, wind = NULL, elev = NULL,
                          time = NULL, wind_height = 2, krs = 0.16) {
  method <- match.arg(method)

  # Checks
  n <- length(date)
  if (!inherits(date, "Date")) stop("date must be of class Date, e.g. as.Date(\"2005-07-01\")")
  if (length(tmax) != n || length(tmin) != n) stop("tmax and tmin need one value per date")
  if (any(tmin > tmax, na.rm = TRUE)) stop("tmin is above tmax on some days")
  if (method == "penman_monteith") {
    if (is.null(wind) || is.null(elev)) stop("penman_monteith needs wind and elev")
    if (length(wind) != n) stop("wind needs one value per date")
  }

  # Daily ETp (mm/day)
  doy <- as.numeric(format(date, "%j"))
  daily <- if (method == "oudin") {
    etp_oudin_day((tmax + tmin) / 2, doy, lat)
  } else {
    etp_pm_day(tmax, tmin, wind, doy, lat, elev, wind_height, krs)
  }

  # To metres: per day, or spread over the model's time steps
  if (is.null(time)) daily / 1000 else spread_daily(daily, date, time, lat = lat)
}
