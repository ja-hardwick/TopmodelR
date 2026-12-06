#' Distance along the river to the outlet
#'
#' For every cell, the distance water travels along the river to reach the
#' outlet, measured from the point where the cell's water joins the river.
#' Hillslope travel isn't included, since [run_dynamic()] already moves
#' water down the hillslopes itself.
#'
#' @param dem A `SpatRaster` of elevations (m)
#' @param river A `SpatRaster` marking river cells, such as the `river`
#'   returned by [build_hrus()]
#' @param seed Random seed for flow directions, which break ties at random.
#'   Use the same value as in [build_hrus()] so the two agree. The user's
#'   random state is restored afterwards. `NULL` for random tie-breaking.
#' @return A `SpatRaster` of distances to the outlet (m)
#' @export
channel_distance <- function(dem, river, seed = 1) {

  if (!is.null(seed)) withr::local_seed(seed)

  fdir <- terra::terrain(dem, v = "flowdir")
  cs   <- terra::res(dem)[1]
  rv   <- terra::values(river)[, 1] %in% c(TRUE, 1)   # river cells as TRUE/FALSE

  # Each cell's downhill neighbour, and the length of that step
  codes <- c(1, 2, 4, 8, 16, 32, 64, 128)
  drow  <- c(0, 1, 1, 1, 0, -1, -1, -1)
  dcol  <- c(1, 1, 0, -1, -1, -1, 0, 1)
  steps <- cs * c(1, sqrt(2), 1, sqrt(2), 1, sqrt(2), 1, sqrt(2))

  fd   <- terra::values(fdir)[, 1]
  k    <- match(fd, codes)
  rc   <- terra::rowColFromCell(fdir, seq_len(terra::ncell(fdir)))
  down <- terra::cellFromRowCol(fdir, rc[, 1] + drow[k], rc[, 2] + dcol[k])
  len  <- steps[k]

  # Distance along the river to the outlet
  d <- rep(NA_real_, terra::ncell(fdir))
  d[rv & (is.na(down) | !rv[down] %in% TRUE)] <- 0     # the outlet
  repeat {
    new  <- d
    todo <- rv & is.na(d) & !is.na(down)
    new[todo] <- len[todo] + d[down[todo]]
    if (identical(new, d)) break
    d <- new
  }

  # Every other cell takes the distance where its water joins the river
  cd <- d
  repeat {
    new  <- cd
    todo <- !rv & !is.na(down)
    new[todo] <- cd[down[todo]]
    if (identical(new, cd)) break
    cd <- new
  }

  terra::setValues(terra::rast(dem), cd)
}
