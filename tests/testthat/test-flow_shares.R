test_that("flow_shares sends water downslope", {
  ext <- c(0, 300, 0, 250)

  # A plane sloping down to the east
  z   <- outer(1:5, 1:6, function(r, c) 100 - 2 * c)
  dem <- terra::rast(z, extent = ext)

  # Units by column; the last column is river, with no unit
  u    <- outer(1:5, 1:6, function(r, c) c(1, 1, 2, 2, 3, NA)[c])
  unit <- terra::rast(u, extent = ext)

  rv    <- outer(1:5, 1:6, function(r, c) as.numeric(c == 6))
  river <- terra::rast(rv, extent = ext)

  W <- flow_shares(dem, unit, river)

  expect_equal(unname(rowSums(W$W_units) + W$W_river), c(1, 1, 1))
  expect_equal(unname(W$W_units["1", "3"]), 0)
  expect_gt(W$W_units["1", "2"], 0.5)
  expect_equal(unname(W$W_river["3"]), 1)
})
