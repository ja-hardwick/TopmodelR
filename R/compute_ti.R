#' Compute topographic index
#'
#' Calculates topographic index, ln(a/tan (beta)), for every cells of a filled digital elevation mode for use in either [make_classes()] or [build_hrus()].
#'
#' @param dem a 'SpatRaster' digital elevation model with puts filled and NA outside the catchment, in m
#' @param min_slope minimum slope for allowed to avoid dividing by zero on flat cells, default is 0.001
#' @return A 'SpatRaster' of topographic index values, ln(m)
#' @param seed Random seed for flow directions, which break ties at random.
#'   Use the same value as in [build_hrus()] so the two agree. The user's
#'   random state is restored afterwards. `NULL` for random tie-breaking.
#' @export
compute_ti <- function(dem, min_slope = 0.001, seed = 1) {

  if (!is.null(seed)) withr::local_seed(seed)

  cs   <- terra::res(dem)[1]

  fdir <- terra::terrain(dem, v = "flowdir")
  acc  <- terra::flowAccumulation(fdir)
  a    <- acc * cs

    tanb <- slope_tanb(dem, min_slope)

  log(a/tanb)
}
