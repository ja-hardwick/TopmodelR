#' Download historical hourly weather from Open-Meteo
#'
#' Downloads hourly weather for a point from the Open-Meteo archive API (no
#' API key needed): the inputs for wet-canopy evaporation
#' (`calculate_etp(method = "wet_canopy")`), and hourly rainfall. The
#' default `model = "era5"` is the ECMWF ERA5 reanalysis (about 25 km grid).
#'
#' Please cite Open-Meteo, and credit Copernicus for ERA5, when using the data.
#'
#' @inheritParams get_openmeteo
#' @return A data frame, one row per hour:
#'   * `time`: date-time, in the time zone used.
#'   * `temp`: air temperature at 2 m (deg C).
#'   * `rh`: relative humidity at 2 m (%).
#'   * `vpd`: vapour pressure deficit (kPa).
#'   * `wind10`, `wind100`: wind speed at 10 m and 100 m (m/s).
#'   * `sw`: incoming shortwave radiation (W/m2), mean over the hour.
#'   * `precip`: precipitation (mm).
#'
#'   The time zone Open-Meteo used is stored in `attr(x, "timezone")`.
#'
#' @examples
#' \donttest{
#' wx <- get_openmeteo_hourly(54.49, -2.09, "2003-12-01", "2003-12-03")
#' head(wx)
#' }
#' @export
get_openmeteo_hourly <- function(lat, lon, start, end, model = "era5", timezone = "GMT") {
  start <- as.Date(start)
  end   <- as.Date(end)
  if (end < start) stop("end is before start")

  vars <- c("temperature_2m", "relative_humidity_2m", "vapour_pressure_deficit",
            "wind_speed_10m", "wind_speed_100m", "shortwave_radiation", "precipitation")
  url <- paste0(
    "https://archive-api.open-meteo.com/v1/archive",
    "?latitude=", lat, "&longitude=", lon,
    "&start_date=", format(start), "&end_date=", format(end),
    "&hourly=", paste(vars, collapse = ","),
    "&wind_speed_unit=ms",
    "&timezone=", utils::URLencode(timezone, reserved = TRUE),
    if (!is.null(model)) paste0("&models=", model)
  )

  om <- tryCatch(jsonlite::fromJSON(url),
                 error = function(e) stop("could not download from Open-Meteo: ",
                                          conditionMessage(e), call. = FALSE))
  hr <- om$hourly

  wx <- data.frame(time    = as.POSIXct(hr$time, format = "%Y-%m-%dT%H:%M", tz = om$timezone),
                   temp    = hr$temperature_2m,
                   rh      = hr$relative_humidity_2m,
                   vpd     = hr$vapour_pressure_deficit,
                   wind10  = hr$wind_speed_10m,
                   wind100 = hr$wind_speed_100m,
                   sw      = hr$shortwave_radiation,
                   precip  = hr$precipitation)
  attr(wx, "timezone") <- om$timezone
  wx
}
