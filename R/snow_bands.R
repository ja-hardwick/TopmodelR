#' Elevation bands for snow
#'
#' Splits the catchment into elevation bands (steps of `band_width` from the
#' lowest point) and works out how much of each HRU, and of the river, lies in
#' each band. Snow is run once per band (see [snow_step()]); the liquid water
#' from each band is then shared to the HRUs with `F`, so HRUs needn't be split
#' by elevation.
#'
#' @param dem Elevation (`SpatRaster`).
#' @param unit Raster of HRU numbers, as `build_hrus()$unit`.
#' @param river Logical raster of river cells, as `build_hrus()$river`.
#' @param band_width Height of each band (m).
#' @param unit_ids HRU numbers in the order used by the model, normally
#'   `build_hrus()$unit_tab$unit`. Default: sorted HRU numbers.
#' @return A list:
#'   * `z`: mean elevation of each band (m).
#'   * `area`: share of the catchment in each band (sums to 1).
#'   * `F`: matrix, one row per HRU and one column per band: the share of the
#'     HRU's area in each band (rows sum to 1).
#'   * `F_river`: share of the river cells in each band (sums to 1).
#'   * `band`: raster of band numbers.
#'   * `band_width`: as given.
#' @export
snow_bands <- function(dem, unit, river, band_width = 100, unit_ids = NULL) {
  terra::compareGeom(dem, unit)
  terra::compareGeom(dem, river)
  z  <- terra::values(dem)[, 1]
  u  <- terra::values(unit)[, 1]
  rv <- terra::values(river)[, 1] %in% TRUE
  ok <- !is.na(z)

  # Bands: steps of band_width from the lowest point; empty bands dropped
  b_raw <- floor((z - min(z[ok])) / band_width) + 1
  used  <- sort(unique(b_raw[ok]))
  b     <- match(b_raw, used)
  nb    <- length(used)
  lev   <- seq_len(nb)

  z_band    <- as.numeric(tapply(z[ok], factor(b[ok], levels = lev), mean))
  band_area <- as.numeric(table(factor(b[ok], levels = lev))) / sum(ok)

  # Share of each HRU's cells in each band (rows sum to 1)
  if (is.null(unit_ids)) unit_ids <- sort(unique(u[!is.na(u)]))
  hill <- ok & !is.na(u)
  tab  <- table(factor(u[hill], levels = unit_ids), factor(b[hill], levels = lev))
  F    <- matrix(as.numeric(tab), nrow = length(unit_ids),
                 dimnames = list(as.character(unit_ids), as.character(lev)))
  F    <- F / rowSums(F)

  # Share of the river cells in each band
  rc      <- as.numeric(table(factor(b[ok & rv], levels = lev)))
  F_river <- if (sum(rc) > 0) rc / sum(rc) else rep(0, nb)

  band_r <- terra::setValues(terra::rast(dem), ifelse(ok, b, NA))
  names(band_r) <- "snow_band"

  list(z = z_band, area = band_area, F = F, F_river = F_river,
       band = band_r, band_width = band_width)
}
