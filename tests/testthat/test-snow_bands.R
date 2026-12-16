
test_that("bands are 100 m steps from the lowest point", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river)
  expect_equal(length(sb$z), 4)
  expect_equal(sb$z, c(245, 345, 445, 545))
  expect_equal(sum(sb$area), 1)
})

test_that("each HRU's band shares sum to 1, and so do the river's", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river)
  expect_equal(unname(rowSums(sb$F)), c(1, 1))
  expect_equal(sum(sb$F_river), 1)
  expect_equal(sb$F_river, c(1, 0, 0, 0))     # the river is all in the lowest band
})

test_that("unit_ids sets the row order", {
  s  <- make_slope()
  sb <- snow_bands(s$dem, s$unit, s$river, unit_ids = c(2, 1))
  expect_equal(rownames(sb$F), c("2", "1"))
})
