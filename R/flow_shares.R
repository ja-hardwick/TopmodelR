flow_shares <- function(dem, unit, river) {
  cs <- terra::res(dem)[1]
  z    <- terra::as.matrix(dem,   wide = TRUE)
  umat <- terra::as.matrix(unit,  wide = TRUE)
  rmat <- terra::as.matrix(river, wide = TRUE)
  nr <- nrow(z); nc <- ncol(z)

  drow <- c(0, 1, 1, 1, 0, -1, -1, -1)                  # E, SE, S, SW, W, NW, N, NE
  dcol <- c(1, 1, 0, -1, -1, -1, 0, 1)
  dist <- cs * c(1, sqrt(2), 1, sqrt(2), 1, sqrt(2), 1, sqrt(2))
  cl   <- cs * c(0.5, 0.354, 0.5, 0.354, 0.5, 0.354, 0.5, 0.354)

  w <- array(0, dim = c(nr, nc, 8))
  for (d in 1:8) {
    zn    <- neighbour(z, drow[d], dcol[d])
    slope <- (z - zn) / dist[d]
    w[, , d] <- pmax(slope, 0, na.rm = TRUE) * cl[d]
  }
  total  <- apply(w, c(1, 2), sum)
  shares <- w / array(total, dim = c(nr, nc, 8))
  shares[is.nan(shares)] <- 0

  from_all <- c(); to_all <- c(); wt_all <- c()
  for (d in 1:8) {
    dest       <- neighbour(umat, drow[d], dcol[d])
    dest_river <- neighbour(rmat, drow[d], dcol[d])
    dest[dest_river %in% TRUE] <- 0
    dest[is.na(dest)]          <- 0
    dest[rmat %in% TRUE]       <- 0

    from_all <- c(from_all, umat)
    to_all   <- c(to_all, dest)
    wt_all   <- c(wt_all, shares[, , d])
  }

  keep  <- !is.na(from_all) & wt_all > 0 & from_all != to_all
  flows <- stats::xtabs(wt_all[keep] ~ from_all[keep] + to_all[keep])
  W_tab <- prop.table(flows, margin = 1)

  ids     <- as.character(sort(unique(umat[!is.na(umat)])))
  W_units <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  W_river <- stats::setNames(numeric(length(ids)), ids)
  for (i in rownames(W_tab)) {
    for (j in colnames(W_tab)) {
      if (j == "0") W_river[i] <- W_tab[i, j] else W_units[i, j] <- W_tab[i, j]
    }
  }

  list(W_units = W_units, W_river = W_river)
}
