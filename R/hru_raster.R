#' Paint HRU values onto the catchment
#'
#' Turns one value per HRU into a raster, by replacing each cell's HRU
#' number with that HRU's value. Give a matrix (one row per map) to get
#' a multi-layer raster.
#'
#' @param unit The HRU raster from [build_hrus()] (`$unit`).
#' @param unit_tab The HRU table from [build_hrus()] (`$unit_tab`).
#' @param values One value per HRU, in the order of `unit_tab`, or a
#'   matrix with one row per map and one column per HRU (e.g. rows of
#'   [hru_states()]).
#' @param names Optional layer names, one per map.
#'
#' @return A `SpatRaster` with one layer per map.
#'
#' @export
hru_raster <- function(unit, unit_tab, values, names = NULL) {
  if (is.null(dim(values))) values <- matrix(values, nrow = 1)   # one map -> one-row matrix
  if (ncol(values) != nrow(unit_tab))
    stop("need one value per HRU (", nrow(unit_tab), "), got ", ncol(values))

  layers <- lapply(seq_len(nrow(values)), function(k) {
    terra::classify(unit, cbind(unit_tab$unit, values[k, ]))
  })
  r <- terra::rast(layers)
  names(r) <- if (is.null(names)) paste0("map", seq_len(nrow(values))) else names
  r
}
