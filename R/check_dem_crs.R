#' Check a DEM is projected in metres
#'
#' Stops if the DEM is in longitude/latitude or in units other than metres,
#' suggesting a UTM zone to project to. Warns if the DEM has no CRS.
#'
#' @param dem A SpatRaster.
#' @return `dem`, invisibly.
#' @noRd
check_dem_crs <- function(dem) {
  if (terra::crs(dem) == "") {
    warning("the DEM has no coordinate reference system; assuming its units are metres",
            call. = FALSE)
    return(invisible(dem))
  }

  if (terra::is.lonlat(dem)) {
    stop("the DEM is in longitude/latitude (degrees), but cell sizes and ",
         "`band_width` must be in metres. Project it first, e.g.\n",
         "  dem <- terra::project(dem, \"", utm_epsg(dem), "\", method = \"bilinear\")",
         call. = FALSE)
  }

  if (!isTRUE(all.equal(terra::linearUnits(dem), 1))) {
    stop("the DEM's units are not metres (1 unit = ", signif(terra::linearUnits(dem), 4),
         " m). Project it to a CRS in metres, e.g.\n",
         "  dem <- terra::project(dem, \"", utm_epsg(dem), "\", method = \"bilinear\")",
         call. = FALSE)
  }

  invisible(dem)
}

#' Suggest a UTM zone for a raster
#'
#' @param r A SpatRaster with a CRS.
#' @return An EPSG code such as `"EPSG:32630"`.
#' @noRd
utm_epsg <- function(r) {
  centre <- terra::crds(terra::project(terra::vect(terra::ext(r), crs = terra::crs(r)),
                                       "EPSG:4326"))
  lon  <- mean(range(centre[, 1]))
  lat  <- mean(range(centre[, 2]))
  zone <- floor((lon + 180) / 6) + 1
  paste0("EPSG:", if (lat >= 0) 32600 + zone else 32700 + zone)
}
