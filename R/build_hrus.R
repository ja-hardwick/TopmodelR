#' Build hydrological response units for run_dynamic()
#'
#' Splits a catchment into hydrological response units (HRUs) by distance
#' band from the river and topographic index class, and works out
#' everything run_dynamic() needs about them.
#'
#' @param dem A filled `SpatRaster` of elevations (m), `NA` outside the catchment.
#' @param river_cells Number of upslope cells needed to count as river. Default 400.
#' @param band_width Width of each distance band (m). Default 250.
#' @param n_band Number of distance bands; the last takes everything beyond. Default 6.
#' @param n_ti Number of topographic index classes. Default 8.
#' @param landuse A landuse `SpatRaster` same extent as DEM
#' @return A list with `unit_tab` (the units table), `W_units` and
#'   `W_river` (flow sharing), and the rasters `unit`, `river` and `ti`.
#' @export
build_hrus <- function(dem, river_cells = 400, band_width = 250,
                        n_band = 6, n_ti = 8, landuse = NULL) {
  cs <- terra::res(dem)[1]

  # River
  fdir  <- terra::terrain(dem, v = "flowdir")
  acc   <- terra::flowAccumulation(fdir)
  river <- acc > river_cells

  # Distance bands and index classes
  dist <- terra::mask(terra::distance(terra::ifel(river, 1, NA)), dem)
  band <- terra::clamp(floor(dist / band_width) + 1, upper = n_band)

  ti     <- compute_ti(dem)
  ti_min <- terra::global(ti, "min", na.rm = TRUE)[1, 1]
  ti_max <- terra::global(ti, "max", na.rm = TRUE)[1, 1]
  cls    <- terra::clamp(floor((ti - ti_min) / ((ti_max - ti_min) / n_ti)) + 1,
                         upper = n_ti)
  if(is.null(landuse)){
    lu <- dem * 0 + 1
    n_lu <- 1
  }else{
    terra::compareGeom(dem, landuse)
    lu <- landuse
    n_lu <- max(terra::values(landuse), na.rm = TRUE)
  }

  unit <- ((band - 1) * n_ti + (cls - 1)) * n_lu + lu

  # Units table
  unit_tab <- terra::zonal(ti, unit, fun = "mean", na.rm = TRUE)
  names(unit_tab) <- c("unit", "index")

  cnt <- terra::freq(unit)
  unit_tab$cells <- cnt$count[match(unit_tab$unit, cnt$value)]
  unit_tab$area  <- unit_tab$cells / sum(cnt$count)
  unit_tab$band  <- (unit_tab$unit - 1) %/% (n_lu * n_ti) + 1
  unit_tab$class <- ((unit_tab$unit - 1) %/% n_lu) %% n_ti + 1
  unit_tab$landuse <- (unit_tab$unit - 1) %% n_lu + 1

  tanb <- terra::clamp(tan(terra::terrain(dem, v = "slope", unit = "radians")),
                       lower = 0.001)
  sl <- terra::zonal(tanb, unit, fun = "mean", na.rm = TRUE)
  unit_tab$tanb <- sl[match(unit_tab$unit, sl[, 1]), 2]

  # Hillslope length, from how many cells drain out of each unit
  fd <- terra::values(fdir)[, 1]
  u  <- terra::values(unit)[, 1]
  rv <- terra::values(river)[, 1]
  codes <- c(1, 2, 4, 8, 16, 32, 64, 128)
  drow  <- c(0, 1, 1, 1, 0, -1, -1, -1)
  dcol  <- c(1, 1, 0, -1, -1, -1, 0, 1)
  rc    <- terra::rowColFromCell(fdir, seq_len(terra::ncell(fdir)))
  k     <- match(fd, codes)
  down  <- terra::cellFromRowCol(fdir, rc[, 1] + drow[k], rc[, 2] + dcol[k])
  dest  <- u[down]
  dest[rv[down] %in% TRUE] <- 0
  dest[rv %in% TRUE]       <- 0
  dest[is.na(down) | is.na(dest)] <- 0
  keep  <- !is.na(u) & dest != u
  n_out <- table(u[keep])
  unit_tab$n_out <- as.numeric(n_out[match(unit_tab$unit, as.numeric(names(n_out)))])
  unit_tab$L     <- unit_tab$cells / unit_tab$n_out * cs
  unit_tab$L[is.na(unit_tab$L)] <- cs

  # Flow sharing, with no loops
  W <- flow_shares(dem, unit, river)
  W <- enforce_order(W$W_units, W$W_river, unit_tab$band, unit_tab$class)

  list(unit_tab = unit_tab, W_units = W$W_units, W_river = W$W_river,
       unit = unit, river = river, ti = ti)
}
