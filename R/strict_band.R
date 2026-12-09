#' Strict flow-step bands
#'
#' Gives every cell a band number such that each hillslope cell drains only
#' to cells in lower bands. River cells are band 0; a hillslope cell's band is
#' 1 + the highest band among the downhill neighbours it drains to. Ordering
#' HRUs by these bands means water can never flow back to an HRU that has
#' already been solved, so no flow shares need removing between bands.
#'
#' The idea of ordering HRUs by flow-path bands follows Dynamic TOPMODEL
#' (Beven and Freer 2001) and the dynatopGIS package. This implementation is
#' our own: bands for all cells are updated together, repeatedly, until they
#' stop changing.
#'
#' Downhill neighbours are those strictly lower than the cell, the same rule
#' `flow_shares()` uses, so every flow share points to a lower band.
#'
#' @param dem Elevation (`SpatRaster`).
#' @param river Logical raster of river cells, on the same grid as `dem`.
#' @param max_iter Maximum number of update passes.
#' @return A `SpatRaster` of bands (0 = river, NA outside the DEM). Cells with
#'   no lower neighbour that aren't river get band 1, with a message.
#' @keywords internal
#' @noRd
strict_band <- function(dem, river, max_iter = 10000) {
  z  <- terra::as.matrix(dem, wide = TRUE)
  rv <- terra::as.matrix(river, wide = TRUE) %in% TRUE
  dim(rv) <- dim(z)
  ok   <- !is.na(z)
  hill <- ok & !rv

  drow <- c(0, 1, 1, 1, 0, -1, -1, -1)                  # E, SE, S, SW, W, NW, N, NE
  dcol <- c(1, 1, 0, -1, -1, -1, 0, 1)

  # Receivers: strictly lower neighbours inside the DEM (same rule as flow_shares)
  recv <- lapply(1:8, function(d) {
    zn <- neighbour(z, drow[d], dcol[d])
    r  <- ok & !is.na(zn) & (z - zn) > 0
    r[is.na(r)] <- FALSE
    r
  })

  # Hillslope cells with nowhere to drain (pits or flats)
  no_out <- hill & (Reduce(`+`, recv) == 0)
  if (any(no_out))
    message(sum(no_out), " hillslope cell(s) have no lower neighbour; given band 1")

  # Start: river 0, hillslope 1; then raise until nothing changes
  b <- matrix(NA_real_, nrow(z), ncol(z))
  b[ok]   <- 0
  b[hill] <- 1

  for (it in seq_len(max_iter)) {
    best <- matrix(0, nrow(z), ncol(z))
    for (d in 1:8) {
      bn   <- neighbour(b, drow[d], dcol[d])
      best <- pmax(best, ifelse(recv[[d]], bn, 0), na.rm = TRUE)
    }
    new <- b
    new[hill] <- 1 + best[hill]
    if (all(new[ok] == b[ok])) break
    b <- new
  }
  if (it == max_iter) stop("strict_band() did not settle after ", max_iter, " passes")

  out <- terra::setValues(dem, as.vector(t(b)))
  names(out) <- "band"
  out
}
