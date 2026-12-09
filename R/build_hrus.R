#' Build hydrological response units (HRUs)
#'
#' Splits a catchment into HRUs by distance from the river, topographic
#' index class and (optionally) land cover, and works out how water flows
#' between them. The result is the input for [run_dynamic()].
#'
#' @param dem A digital elevation model (`SpatRaster`), ideally breached
#'   or filled with [breach_dem()].
#' @param river_cells Number of upslope cells needed for a cell to count
#'   as river.
#' @param band_width Width of each distance band from the river (m).
#' @param n_band Number of distance bands; cells further away go in the last.
#' @param n_ti Number of topographic index classes.
#' @param landcover Optional land-cover raster on the same grid as `dem`, with
#'   groups numbered 1, 2, 3, ...
#' @param ti_breaks How to split the topographic index into classes:
#'   `"quantile"` (equal numbers of hillslope cells in each class) or
#'   `"equal"`(equal-width steps over all cells) .
#' @param separate_river If `TRUE` (default), river cells are left out of the HRUs, so
#'   index classes and HRUs describe hillslopes only.
#' @param seed Random seed used while building. Flow directions break ties
#'   between equally steep neighbours at random, so a fixed seed makes the
#'   HRUs repeatable. The user's random state is restored afterwards. Use
#'   `NULL` for random tie-breaking.
#' @param landcover_names Optional names for the land-use groups, in order
#'   (e.g. `c("bog", "moorland", "pasture")` for groups 1, 2, 3). Added to
#'   `unit_tab` as `landcover_name`, so parameters can be given by name with
#'   [lc_values()].
#' @param band_method How to make the bands: `"distance"` (straight-line
#'   distance to the river, in steps of `band_width`) or `"strict"` (flow-step
#'   bands from the river, grouped into `n_band` groups with equal numbers of
#'   hillslope cells). With `"strict"`, cells only drain to their own band or a
#'   lower one, so no flow is removed between bands; `band_width` is ignored.
#' @return A list:
#'   * `unit_tab`: one row per HRU, with its index, cells, area share,
#'     band, class, land cover, slope (`tanb`) and effective length (`L`).
#'   * `W_units`: share of each HRU's outflow going to each other HRU.
#'   * `W_river`: share of each HRU's outflow going to the river.
#'   * `unit`: raster of HRU numbers.
#'   * `river`: raster of river cells.
#'   * `ti`: raster of the topographic index.
#'
#' @export
build_hrus <- function(dem, river_cells = 400, band_width = 250,
                       n_band = 6, n_ti = 8, landcover = NULL,
                       ti_breaks = c("quantile", "equal"), separate_river = TRUE,
                       seed = 1, landcover_names = NULL, band_method = c("distance", "strict")) {
  check_dem_crs(dem)

  if (!is.null(seed)) withr::local_seed(seed)

  ti_breaks <- match.arg(ti_breaks)
  band_method <- match.arg(band_method)

  cs <- terra::res(dem)[1]

  # River
  fdir  <- terra::terrain(dem, v = "flowdir")
  acc   <- terra::flowAccumulation(fdir)
  river <- acc > river_cells

  # Distance bands
  # Bands from the river
  if (band_method == "distance") {
    # Straight-line distance, in steps of band_width
    dist <- terra::mask(terra::distance(terra::ifel(river, 1, NA)), dem)
    band <- terra::clamp(floor(dist / band_width) + 1, upper = n_band)
  } else {
    sb <- strict_band(dem, river)
    if (is.null(n_band)) {
      # One band per strict-band value: no cell can drain within its own band
      band <- terra::ifel(sb == 0, 1, sb)          # river cells (0) share band 1
    } else {
      # Grouped so each group has equal numbers of hillslope cells
      hill_b <- terra::values(terra::mask(sb, river, maskvalues = 1), na.rm = TRUE)
      brk    <- unique(stats::quantile(hill_b, probs = seq(0, 1, length.out = n_band + 1),
                                       names = FALSE))
      band   <- terra::app(sb, function(v) findInterval(v, brk, all.inside = TRUE))
    }
  }

  # Topographic index classes
  ti <- compute_ti(dem)
  names(ti) <- "ti"

  if (ti_breaks == "equal") {
    # Equal-width classes over all cells (original method)
    ti_min <- terra::global(ti, "min", na.rm = TRUE)[1, 1]
    ti_max <- terra::global(ti, "max", na.rm = TRUE)[1, 1]
    cls    <- terra::clamp(floor((ti - ti_min) / ((ti_max - ti_min) / n_ti)) + 1,
                           upper = n_ti)
  } else {
    # Quantile classes: equal numbers of hillslope (non-river) cells in each
    hill   <- terra::values(terra::mask(ti, river, maskvalues = 1), na.rm = TRUE)
    breaks <- stats::quantile(hill, probs = seq(0, 1, length.out = n_ti + 1), names = FALSE)
    cls    <- terra::app(ti, function(v) findInterval(v, breaks, all.inside = TRUE))
  }

  # Land cover
  if (is.null(landcover)) {
    lu   <- dem * 0 + 1
    n_lu <- 1
  } else {
    terra::compareGeom(dem, landcover)
    lu   <- landcover
    n_lu <- max(terra::values(landcover), na.rm = TRUE)
  }

  # HRU number: one for each combination of band, class and land cover
  unit <- ((band - 1) * n_ti + (cls - 1)) * n_lu + lu

  n_cells <- sum(terra::freq(unit)$count)               # all cells, before any are removed
  if (separate_river) unit <- terra::mask(unit, river, maskvalues = 1)   # river cells: no HRU

  # Units table
  unit_tab <- terra::zonal(ti, unit, fun = "mean", na.rm = TRUE)
  names(unit_tab) <- c("unit", "index")

  cnt <- terra::freq(unit)
  unit_tab$cells   <- cnt$count[match(unit_tab$unit, cnt$value)]
  unit_tab$area <- unit_tab$cells / n_cells
  unit_tab$band    <- (unit_tab$unit - 1) %/% (n_lu * n_ti) + 1
  unit_tab$class   <- ((unit_tab$unit - 1) %/% n_lu) %% n_ti + 1
  unit_tab$landcover <- (unit_tab$unit - 1) %% n_lu + 1

  tanb <- slope_tanb(dem)

  if (!is.null(landcover_names)) {
    if (length(landcover_names) != n_lu)
      stop("landcover_names needs one name per land cover group (", n_lu, ")")
    unit_tab$landcover_name <- landcover_names[unit_tab$landcover]
  }

  sl <- terra::zonal(tanb, unit, fun = "mean", na.rm = TRUE)
  unit_tab$tanb <- sl[match(unit_tab$unit, sl[, 1]), 2]

  # Hillslope length, from how many cells drain out of each unit
  fd <- terra::values(fdir)[, 1]
  u  <- terra::values(unit)[, 1]
  rv <- terra::values(river)[, 1]
  codes <- c(1, 2, 4, 8, 16, 32, 64, 128)
  drow  <- c(0, 1, 1, 1, 0, -1, -1, -1)
  dcol  <- c(1, 1, 0, -1, -1, -1, 0, 1)
  rc    <- terra::rowColFromCell(fdir, seq_len(terra::ncell(fdir)))
  k     <- match(fd, codes)
  down  <- terra::cellFromRowCol(fdir, rc[, 1] + drow[k], rc[, 2] + dcol[k])
  dest  <- u[down]
  dest[rv[down] %in% TRUE] <- 0
  dest[rv %in% TRUE]       <- 0
  dest[is.na(down) | is.na(dest)] <- 0
  keep  <- !is.na(u) & dest != u
  n_out <- table(u[keep])
  unit_tab$n_out <- as.numeric(n_out[match(unit_tab$unit, as.numeric(names(n_out)))])
  unit_tab$L     <- unit_tab$cells / unit_tab$n_out * cs
  unit_tab$L[is.na(unit_tab$L)] <- cs

  # Flow sharing, with no loops
  W <- flow_shares(dem, unit, river)
  W <- enforce_order(W$W_units, W$W_river, unit_tab$band, unit_tab$class)

  list(unit_tab = unit_tab, W_units = W$W_units, W_river = W$W_river,
       unit = unit, river = river, ti = ti)
}
