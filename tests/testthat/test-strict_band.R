make_rast <- function(m) terra::rast(m)

test_that("a tilted plane gives bands equal to cells from the river", {
  z  <- matrix(rep(1:6, each = 5), nrow = 5)            # rises to the east
  rv <- matrix(FALSE, 5, 6); rv[, 1] <- TRUE             # river along the west edge
  b  <- terra::as.matrix(strict_band(make_rast(z), make_rast(rv)), wide = TRUE)
  expect_equal(b, matrix(rep(0:5, each = 5), nrow = 5))
})

test_that("every cell drains only to lower bands", {
  set.seed(42)
  xy <- expand.grid(r = 1:30, c = 1:30)
  z  <- matrix(sqrt((xy$r - 1)^2 + (xy$c - 15)^2) + runif(900, 0, 0.5), 30, 30)
  rv <- matrix(FALSE, 30, 30); rv[1, ] <- TRUE           # river along the top
  b  <- terra::as.matrix(suppressMessages(strict_band(make_rast(z), make_rast(rv))), wide = TRUE)

  drow <- c(0, 1, 1, 1, 0, -1, -1, -1); dcol <- c(1, 1, 0, -1, -1, -1, 0, 1)
  hill <- !rv
  for (d in 1:8) {
    zn <- neighbour(z, drow[d], dcol[d])
    bn <- neighbour(b, drow[d], dcol[d])
    drains <- hill & !is.na(zn) & (z - zn) > 0
    expect_true(all(bn[drains] < b[drains]))
  }
})

test_that("river cells are band 0 and cells outside the DEM stay NA", {
  z  <- matrix(rep(1:4, each = 4), nrow = 4); z[4, 4] <- NA
  rv <- matrix(FALSE, 4, 4); rv[, 1] <- TRUE
  b  <- terra::as.matrix(strict_band(make_rast(z), make_rast(rv)), wide = TRUE)
  expect_true(all(b[, 1] == 0))
  expect_true(is.na(b[4, 4]))
})

test_that("a pit with no lower neighbour gets band 1, with a message", {
  z  <- matrix(5, 5, 5); z[, 1] <- 1; z[3, 3] <- 0       # a hole in the middle
  rv <- matrix(FALSE, 5, 5); rv[, 1] <- TRUE
  expect_message(b <- strict_band(make_rast(z), make_rast(rv)), "no lower neighbour")
  expect_equal(terra::as.matrix(b, wide = TRUE)[3, 3], 1)
})
