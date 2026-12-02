test_that("dynamic model conserves water", {
  unit_tab <- data.frame(area = c(0.6, 0.4), tanb = c(0.1, 0.05), L = c(200, 100))
  W_units  <- matrix(c(0, 1,
                       0, 0), nrow = 2, byrow = TRUE)   # unit 1 drains to unit 2
  W_river  <- c(0, 1)                                    # unit 2 drains to the river

  rain <- c(0, 0.005, 0.01, 0.002, 0, 0, 0, 0)
  ETp  <- rep(0.0001, 8)

  out <- run_dynamic(rain = rain, ETp = ETp, unit_tab = unit_tab,
                     W_units = W_units, W_river = W_river,
                     S0 = 0.02, Sr0 = 0.01, SrMax = 0.04,
                     m = 0.03, lnTe = 2, td = 50, dt = 1, k0 = 0.004)

  expect_equal(sum(rain) - sum(out$qtot) - sum(out$ea),
               (0.02 - tail(out$s, 1)) + (0.01 - tail(out$srz, 1)) +
                 tail(out$suz, 1) + tail(out$sur, 1))
})

z  <- as.matrix(dem_test, wide = TRUE)   # elevations as a matrix, rows x columns
nr <- nrow(z); nc <- ncol(z)

drow <- c(0, 1, 1, 1, 0, -1, -1, -1)                # E, SE, S, SW, W, NW, N, NE
dcol <- c(1, 1, 0, -1, -1, -1, 0, 1)
dist <- cs * c(1, sqrt(2), 1, sqrt(2), 1, sqrt(2), 1, sqrt(2))
cl   <- cs * c(0.5, 0.354, 0.5, 0.354, 0.5, 0.354, 0.5, 0.354)   # contour lengths

# Elevation of each cell's neighbour in direction d (NA beyond the map edge)
neighbour <- function(z, dr, dc) {
  out <- matrix(NA, nrow(z), ncol(z))
  rows <- max(1, 1 - dr):min(nrow(z), nrow(z) - dr)
  cols <- max(1, 1 - dc):min(ncol(z), ncol(z) - dc)
  out[rows, cols] <- z[rows + dr, cols + dc]
  out
}

# Weight towards each direction: slope x contour length, downhill only
w <- array(0, dim = c(nr, nc, 8))
for (d in 1:8) {
  zn <- neighbour(z, drow[d], dcol[d])
  slope <- (z - zn) / dist[d]
  w[, , d] <- pmax(slope, 0, na.rm = TRUE) * cl[d]
}

# Divide by the total, so each cell's shares sum to 1
total  <- apply(w, c(1, 2), sum)
shares <- w / array(total, dim = c(nr, nc, 8))
round(shares[30, 10, ], 3)
sum(shares[30, 10, ])

umat <- as.matrix(unit_test,  wide = TRUE)
rmat <- as.matrix(river_test, wide = TRUE)

from_all <- c(); to_all <- c(); wt_all <- c()

for (d in 1:8) {
  dest_unit  <- neighbour(umat, drow[d], dcol[d])   # unit of the neighbour in direction d
  dest_river <- neighbour(rmat, drow[d], dcol[d])   # is that neighbour a river cell?

  dest <- dest_unit
  dest[dest_river %in% TRUE] <- 0                   # flowing into the river
  dest[is.na(dest)]          <- 0                   # flowing off the map or out of the catchment
  dest[rmat %in% TRUE]       <- 0                   # river cells send everything to the river

  from_all <- c(from_all, umat)
  to_all   <- c(to_all, dest)
  wt_all   <- c(wt_all, shares[, , d])
}

keep <- !is.na(from_all) & wt_all > 0 & from_all != to_all
flows <- xtabs(wt_all[keep] ~ from_all[keep] + to_all[keep])
W_mfd <- prop.table(flows, margin = 1)
round(W_mfd, 3)
