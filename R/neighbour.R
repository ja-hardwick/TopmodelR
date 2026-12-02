# Elevation of each cell's neighbour in direction d (NA beyond the map edge)
neighbour <- function(z, dr, dc) {
  out <- matrix(NA, nrow(z), ncol(z))
  rows <- max(1, 1 - dr):min(nrow(z), nrow(z) - dr)
  cols <- max(1, 1 - dc):min(ncol(z), ncol(z) - dc)
  out[rows, cols] <- z[rows + dr, cols + dc]
  out
}
