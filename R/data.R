#' River Greta at Rutherford Bridge: hourly rain and flow
#'
#' Hourly rainfall and river flow for the River Greta, a tributary of the
#' Tees in County Durham, England, gauged at Rutherford Bridge near Bowes
#' (OS grid NZ 034 122). The catchment drains about 86 km² of upland
#' moorlandof the North Pennines. The record runs from December 2002 to January 2012. Land cover varies but is domainted by peatland and moorland.
#'
#' Hourly timeseries data is aggregated from 15-minute records: rain is summed and flow is
#' averaged.
#'
#' A matching 50 m DEM, clipped to the catchment (86.8 km²), is included within
#' the package:
#' `terra::rast(system.file("extdata", "greta_dem.tif", package = "topmodelR"))`.
#'
#' #' A breached copy (depressions removed with [breach_dem()]), ready for
#' [build_hrus()], is also included:
#' `terra::rast(system.file("extdata", "greta_dem_breached.tif", package = "topmodelR"))`.
#'
#'#' A matching resampled 50 m land cover raster, clipped to the catchment (86.8 km²), is included within
#' the package:
#' `terra::rast(system.file("extdata", "greta_landcover.tif", package = "topmodelR"))`.
#'
#'
#' @format A data frame with 79,584 rows and 3 columns:
#' \describe{
#'   \item{dateTime}{Start of the hour (UTC).}
#'   \item{rain_mm}{Rainfall during the hour (mm).}
#'   \item{q_m3s}{Mean river flow during the hour (m³/s).}
#' }
#'
#' @source **Rainfall and river flow:** Environment Agency Hydrology Data
#'   Explorer, <https://environment.data.gov.uk/hydrology>. Contains
#'   Environment Agency information © Environment Agency and/or database
#'   right.
#'
#'   **Digital Elevation Model:** OS Terrain 50, clipped to the catchment. Contains OS data
#'   © Crown copyright and database right (2026). Both under the Open
#'   Government Licence v3.0,
#'   <https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/>.
#'
#'   **Land cover:** European Environment Agency (2020). CORINE Land Cover 2018
#'   (raster 100 m), version 2020_20u1 \[Data set\].
#'   <https://doi.org/10.2909/960998c1-1870-4e82-8051-6485205ebbac>.
#'   Generated using European Union's Copernicus Land Monitoring Service
#'   information; accessed through Google Earth Engine
#'   (COPERNICUS/CORINE/V20/100m) on 04.12.2026. Modified: reprojected to
#'   the DEM's 50 m grid and clipped to the catchment.
#'   Prepared by `data-raw/greta.R`.
#'   Prepared by `data-raw/greta.R`.
"greta"

