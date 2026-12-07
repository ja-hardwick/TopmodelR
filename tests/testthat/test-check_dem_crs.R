make_dem <- function(crs, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000) {
  terra::rast(nrows = 10, ncols = 10, xmin = xmin, xmax = xmax,
              ymin = ymin, ymax = ymax, crs = crs, vals = 1:100)
}

test_that("a metre DEM passes", {
  expect_silent(check_dem_crs(make_dem("EPSG:27700")))
})

test_that("a longitude/latitude DEM stops and suggests UTM", {
  dem <- make_dem("EPSG:4326", xmin = -2.2, xmax = -2.0, ymin = 54.4, ymax = 54.6)
  expect_error(check_dem_crs(dem), "EPSG:32630")     # Greta is in UTM zone 30N
})

test_that("southern hemisphere gets a 327xx zone", {
  dem <- make_dem("EPSG:4326", xmin = 153.0, xmax = 153.1, ymin = -27.5, ymax = -27.4)
  expect_error(check_dem_crs(dem), "EPSG:32756")     # Brisbane, zone 56S
})

test_that("a DEM in feet stops", {
  dem <- make_dem("EPSG:2272", xmin = 2.6e6, xmax = 2.601e6, ymin = 2.3e5, ymax = 2.31e5)
  expect_error(check_dem_crs(dem), "not metres")
})

test_that("a DEM with no CRS warns", {
  expect_warning(check_dem_crs(make_dem("")), "no coordinate reference system")
})
