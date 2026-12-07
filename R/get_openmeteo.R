#' Download historical daily weather variables from Open-Meteo
#'
#' Downloads historical daily weather for a point from the Open-Meteo
#' archive API (no API key needed): the inputs for [calculate_etp()].
#' Wind is averaged from hourly values to give a daily mean.
#'
#' The default `model = "era5"` is the ECMWF ERA5 reanalysis (about 25 km
#' grid from 1940 onwards).
#'
#' Please cite Open-Meteo when using the data.
#'
#' @param lat,lon Latitude and longitude (decimal degrees).
#' @param start,end First and last dates, e.g. `"2003-09-01"`.
#' @param model Open-Meteo weather model, `"era5"` by default; `NULL` for
#'   Open-Meteo's "best match".
#' @param timezone Time zone that defines each day, e.g. `"Europe/London"`
#'   or `"Australia/Brisbane"`. `"auto"` uses the local zone at `lat`, `lon`.
#'   The default `"GMT"` is fine for the UK and western Europe in winter; use
#'   `"auto"` elsewhere, or days will run from midnight GMT rather than local
#'   midnight.
#'
#' @return A data frame, one row per day:
#'   * `date`: date.
#'   * `tmax`, `tmin`: maximum and minimum air temperature at 2 m (deg C).
#'   * `wind`: mean wind speed at 10 m (m/s); use `wind_height = 10` in
#'     [calculate_etp()].
#'   * `et0`: Open-Meteo's FAO-56 reference evapotranspiration (mm per day),
#'     useful for checking.
#'   * The time zone Open-Meteo used is stored in `attr(x, "timezone")`.
#'
#' @examples
#' \donttest{
#' wx <- get_openmeteo(54.49, -2.09, "2003-09-01", "2003-09-07")
#' ETp <- calculate_etp("penman_monteith", wx$tmax, wx$tmin, wx$date,
#'                      lat = 54.49, wind = wx$wind, elev = 400, wind_height = 10)
#' }
#'
#' @export
get_openmeteo <- function(lat, lon, start, end, model = "era5", timezone = "GMT") {
  start <- as.Date(start)
  end   <- as.Date(end)
  if (end < start) stop("end is before start")

  url <- paste0(
    "https://archive-api.open-meteo.com/v1/archive",
    "?latitude=", lat, "&longitude=", lon,
    "&start_date=", format(start), "&end_date=", format(end),
    "&daily=temperature_2m_max,temperature_2m_min,et0_fao_evapotranspiration",
    "&hourly=wind_speed_10m&wind_speed_unit=ms",
    "&timezone=", utils::URLencode(timezone, reserved = TRUE),
    if (!is.null(model)) paste0("&models=", model)
  )

  om <- tryCatch(jsonlite::fromJSON(url),
                 error = function(e) stop("could not download from Open-Meteo: ",
                                          conditionMessage(e), call. = FALSE))

  wx <- data.frame(date = as.Date(om$daily$time),
                   tmax = om$daily$temperature_2m_max,
                   tmin = om$daily$temperature_2m_min,
                   et0  = om$daily$et0_fao_evapotranspiration)

  # Daily mean wind speed from the hourly values
  wind_day <- as.Date(substr(om$hourly$time, 1, 10))
  wind     <- tapply(om$hourly$wind_speed_10m, wind_day, mean)
  wx$wind  <- as.numeric(wind[as.character(wx$date)])

    wx <- wx[, c("date", "tmax", "tmin", "wind", "et0")]
  attr(wx, "timezone") <- om$timezone
  wx
}
