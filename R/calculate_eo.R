#' Wet-canopy evaporation rate
#'
#' Hourly evaporation from a wet canopy: Penman-Monteith with the surface
#' resistance set to zero and an aerodynamic resistance worked out from tree
#' height and leaf area index (Eliades et al., 2022, eqs. 3-7, after
#' Shuttleworth and Gurney, 1990). Use it as `Eo` in [run_dynamic()] with
#' `interception = "store"`.
#'
#' Wind at the reference height (`hc + z_above`) comes from a log profile
#' between the 10 m and 100 m winds. Net radiation is shortwave less the
#' FAO-56 hourly longwave loss, with cloudiness from each day's total
#' shortwave. Atmospheric stability is ignored, as in the paper.
#'
#' A tall canopy has a very small aerodynamic resistance (a few s/m in
#' strong wind), so wet-canopy evaporation during rain is very sensitive to
#' the vapour pressure deficit: a few per cent of humidity can change it
#' tenfold, and gridded weather such as ERA5 is not that precise. `ratio`
#' avoids this by setting evaporation in rain hours from the rain rate, as
#' measured in field studies, and using Penman-Monteith only for drying
#' between showers.
#'
#' @param wx Hourly weather from [get_openmeteo_hourly()], or a data frame
#'   with the same columns (`time`, `temp`, `rh`, `vpd`, `wind10`,
#'   `wind100`, `sw`).
#' @param lat Latitude (decimal degrees).
#' @param elev Elevation (m above sea level).
#' @param hc Canopy height (m). One value, or several (for example one per
#'   HRU), giving one column each.
#' @param LAI Leaf area index, one value or one per `hc`.
#' @param albedo Canopy albedo (default 0.12, typical of forest).
#' @param z_above Height of the reference level above the canopy (m).
#' @param rain Rainfall for each row of `wx` (m per time step), needed with
#'   `ratio`.
#' @param ratio Optional Gash ratio of mean wet-canopy evaporation to mean
#'   rainfall rate during rain (Ec/R in Eliades et al., 2022; published
#'   values for pine are about 0.01-0.25). If given, rain hours use
#'   `Eo = ratio * rain`, and dry hours use Penman-Monteith.
#' @return Wet-canopy evaporation (m per hour): a vector for one `hc`, or a
#'   matrix with one row per hour and one column per `hc`. Zero where
#'   `hc` is zero.
#' @references
#' Eliades, M., Bruggeman, A., Djuma, H., Christou, A., Rovanias, K. and
#' Lubczynski, M. W. (2022). Testing three rainfall interception models and
#' different parameterization methods with data from an open Mediterranean
#' pine forest. Agricultural and Forest Meteorology, 313, 108755.
#'
#' Allen, R. G., Pereira, L. S., Raes, D. and Smith, M. (1998). Crop
#' evapotranspiration. FAO Irrigation and Drainage Paper 56.
#'
#' Gash, J. H. C. (1979). An analytical model of rainfall interception by
#' forests. Quarterly Journal of the Royal Meteorological Society, 105,
#' 43-55.
#' @export
calculate_eo <- function(wx, lat, elev, hc, LAI, albedo = 0.12, z_above = 2,
                         rain = NULL, ratio = NULL) {
  need <- c("time", "temp", "rh", "vpd", "wind10", "wind100", "sw")
  if (!all(need %in% names(wx)))
    stop("wx needs columns: ", paste(setdiff(need, names(wx)), collapse = ", "))
  if (!is.null(ratio) && is.null(rain)) stop("`ratio` needs `rain`")
  if (!is.null(rain) && length(rain) != nrow(wx)) stop("rain needs one value per row of wx")
  wet <- if (is.null(rain)) rep(FALSE, nrow(wx)) else rain > 0
  LAI <- rep(LAI, length.out = length(hc))

  # Air properties (FAO-56)
  Tm     <- wx$temp
  delta  <- 4098 * sat_vp(Tm) / (Tm + 237.3)^2            # slope of vapour pressure curve, kPa/C
  P      <- 101.3 * ((293 - 0.0065 * elev) / 293)^5.26    # air pressure, kPa
  gamma  <- 0.000665 * P                                  # psychrometric constant, kPa/C
  rho    <- P / (0.287 * 1.01 * (Tm + 273.16))            # air density, kg/m3
  cp     <- 1.013e-3                                      # specific heat of air, MJ/kg/C
  lambda <- 2.45                                          # latent heat, MJ/kg

  # Net radiation, MJ/m2 per hour
  Rs      <- wx$sw * 0.0036                               # W/m2 -> MJ/m2/h
  day     <- as.Date(format(wx$time, "%Y-%m-%d"))
  doy     <- as.numeric(format(wx$time, "%j"))
  Rso_day <- (0.75 + 2e-5 * elev) * ra_extra(doy, lat)    # clear-sky daily total
  Rs_day  <- stats::ave(Rs, day, FUN = sum)
  cloud   <- pmin(1, ifelse(Rso_day > 0, Rs_day / Rso_day, 0.5))
  ea      <- sat_vp(Tm) * wx$rh / 100                     # actual vapour pressure, kPa
  Rnl     <- 2.043e-10 * (Tm + 273.16)^4 * (0.34 - 0.14 * sqrt(ea)) * (1.35 * cloud - 0.35)
  Rn      <- (1 - albedo) * Rs - Rnl

  # Canopy aerodynamics (eqs. 5-7) and evaporation (eqs. 3-4), one column per hc
  Cd <- (-1 + exp(0.909 - 3.03 * 0.05))^4 / 4
  rts <- if (is.null(ratio)) rep(NA_real_, length(hc)) else rep(ratio, length.out = length(hc))
  eo_one <- function(h, lai, rt) {
    if (h <= 0) return(rep(0, nrow(wx)))
    d  <- 1.1 * h * log(1 + (Cd * lai)^0.25)
    z0 <- 0.3 * (h - d)
    z  <- h + z_above
    uz <- pmax(0.1, wx$wind10 + (wx$wind100 - wx$wind10) * log(z / 10) / log(10))
    ra <- log((z - d) / z0)^2 / (0.41^2 * uz)             # s/m
    Eo <- (delta * Rn + 3600 * rho * cp * wx$vpd / ra) / (lambda * (delta + gamma))
    Eo <- pmax(0, Eo) / 1000                              # mm/h -> m/h
    if (!is.na(rt)) Eo[wet] <- rt * rain[wet]             # rain hours: Gash ratio
    Eo
  }
  out <- mapply(eo_one, hc, LAI, rts)
  if (length(hc) == 1) as.vector(out) else out
}
