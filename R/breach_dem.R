#' Hydro-enforce a DEM by breaching at least cost
#'
#' Breaches depressions so water can always flow downhill to the catchment edge,
#' using WhiteboxTools' least-cost breaching (Lindsay, 2016). Breaching
#' cuts a channel through each depression, usually changing fewer cells
#' than filling. Depressions that can't be breached within `dist` are filled, and
#' filled areas are given a tiny slope so flow directions work across them.
#'
#' Needs the whitebox package and the WhiteboxTools program: install them
#' with `install.packages("whitebox")` then `whitebox::install_whitebox()`.
#'
#' @param dem A `SpatRaster` of elevations (m), `NA` outside the catchment.
#' @param dist Longest breach channel allowed, in cells. Default 20.
#' @param fill Fill pits that can't be breached? Default `TRUE`.
#' @param flat_increment Height added per cell across filled areas (m),
#'   so they slope towards their outlet. Default 0.001.
#' @return A `SpatRaster` of the breached DEM (m).
#' @references Lindsay, J. B. (2016). Efficient hybrid breaching-filling
#'   sink removal methods for flow path enforcement in digital elevation
#'   models. Hydrological Processes, 30(6), 846-857.
#' @export
breach_dem <- function(dem, dist = 20, fill = TRUE, flat_increment = 0.001) {
  if (!requireNamespace("whitebox", quietly = TRUE)) {
    stop("breach_dem() needs the whitebox package: install.packages(\"whitebox\")")
  }
  if (!isTRUE(whitebox::check_whitebox_binary())) {
    stop("breach_dem() needs WhiteboxTools: run whitebox::install_whitebox()")
  }
  if (terra::crs(dem) == "") {
    stop("dem has no coordinate reference system; set one with terra::crs(dem) <- \"EPSG:27700\" (or your own)")
  }

  in_file  <- tempfile(fileext = ".tif")
  out_file <- tempfile(fileext = ".tif")

  terra::writeRaster(dem, in_file, datatype = "FLT4S", NAflag = -9999,
                     gdal = c("COMPRESS=NONE"))

  whitebox::wbt_breach_depressions_least_cost(
    dem = in_file, output = out_file,
    dist = dist, fill = fill, flat_increment = flat_increment
  )

  if (!file.exists(out_file)) stop("WhiteboxTools did not produce an output file")
  out <- terra::toMemory(terra::rast(out_file))   # load into memory
  names(out) <- names(dem)
  out
}
