#' Slope (tan beta) of every cell, including the catchment edge
#'
#' Pads the DEM by one cell (each missing cell gets the mean of its
#' neighbours) so edge cells have a full set of neighbours, works out the
#' slope, then cuts it back to the catchment. Very flat cells are raised to
#' `min_slope` so the topographic index stays finite.
#'
#' @param dem A digital elevation model (`SpatRaster`).
#' @param min_slope Smallest allowed tan(slope).
#'
#' @return A `SpatRaster` of tan(slope), with a value in every catchment cell.
#' @noRd
slope_tanb <- function(dem, min_slope = 0.001) {
  dem_pad <- terra::extend(dem, 1)                      # add one empty ring of cells
  dem_pad <- terra::focal(dem_pad, w = 3, fun = mean, na.rm = TRUE, na.policy = "only")
  tanb    <- tan(terra::terrain(dem_pad, v = "slope", unit = "radians"))
  tanb    <- terra::mask(terra::crop(tanb, dem), dem)   # back to the original grid and catchment
  terra::clamp(tanb, lower = min_slope)
}
