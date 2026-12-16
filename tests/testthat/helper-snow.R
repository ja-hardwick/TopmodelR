# Shared by test-snow_bands.R and test-snow_model.R
make_slope <- function() {
  z   <- matrix(rep(seq(200, 590, length.out = 40), each = 10), 10, 40)   # rises to the east
  dem <- terra::rast(z, crs = "EPSG:27700", extent = terra::ext(0, 4000, 0, 1000))
  rv  <- dem * 0; rv[, 1:2] <- 1; rv <- rv == 1                           # river: west edge
  un  <- dem * 0 + 1; un[1:5, ] <- 2                                       # two HRUs: north, south
  un  <- terra::mask(un, rv, maskvalues = 1)
  list(dem = dem, unit = un, river = rv)
}
