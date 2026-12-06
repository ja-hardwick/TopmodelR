test_that("build_hrus quantile classes spread cells evenly", {
  # A small synthetic valley draining south
  nr <- 30; nc <- 21
  z  <- outer(1:nr, 1:nc, function(i, j) 100 + (nr - i) + 2 * abs(j - 11))
  dem <- terra::rast(nrows = nr, ncols = nc, xmin = 0, xmax = nc * 50,
                     ymin = 0, ymax = nr * 50, crs = "EPSG:27700")
  terra::values(dem) <- as.vector(t(z))

  ue <- build_hrus(dem, river_cells = 20, band_width = 200, n_band = 4, n_ti = 4)
  uq <- build_hrus(dem, river_cells = 20, band_width = 200, n_band = 4, n_ti = 4,
                   ti_breaks = "quantile")

  # Both cover the catchment, and every HRU's outflow shares add to 1
  for (u in list(ue, uq)) {
    expect_equal(sum(u$unit_tab$area), 1)
    expect_equal(unname(rowSums(u$W_units) + u$W_river), rep(1, nrow(u$unit_tab)))
  }

  # Quantile classes are more even than equal-width ones
  cells_q <- tapply(uq$unit_tab$cells, uq$unit_tab$class, sum)
  cells_e <- tapply(ue$unit_tab$cells, ue$unit_tab$class, sum)
  expect_lt(sd(cells_q) / mean(cells_q), sd(cells_e) / mean(cells_e))

  # The index layer is named, and a bad choice gives an error
  expect_equal(names(uq$ti), "ti")
  expect_error(build_hrus(dem, ti_breaks = "log"))
})
