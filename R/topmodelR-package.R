#' topmodelR: TOPMODEL in R
#'
#' A from-scratch implementation of TOPMODEL (Beven and Kirkby, 1979;
#' Beven et al., 1995) and of a dynamic, spatially distributed version
#' after Beven and Freer (2001), with tools for preparing inputs from a
#' DEM and for comparing simulations with observations.
#'
#' @section Two models:
#' * **Classic** ([run_topmodel()]): one catchment-wide saturated store,
#'   with local wetness worked out from the topographic index.
#' * **Dynamic** ([run_dynamic()]): the catchment is split into
#'   hydrological response units (HRUs), each with its own stores, and
#'   water flows between them downslope.
#'
#' @section Units and conventions:
#' * Depths of water are in metres, and fluxes are in metres per time step.
#' * Rates such as `k0` and `qs0` are per hour; `dt` converts them to per time step.
#' * **Deficits** are empty space and go up when water leaves.
#'   **Storage** is water held and goes up when water arrives.
#' * Capitals (`Sbar`, `Srz`, `Suz`) are working values inside the loop;
#'   lowercase (`sbar`, `srz`, `suz`) are the records returned.
#' * A trailing `0` (`Sr0`, `qs0`, `S0`) means the value at the start.
#' * Catchment totals are area-weighted sums over classes or units.
#'
#' @section Inputs:
#' | Name | Meaning | Units |
#' |---|---|---|
#' | `rain` | Rainfall, one value per time step | m per time step |
#' | `ETp` | Potential evapotranspiration, one value per time step | m per time step |
#' | `dt` | Length of each time step | h |
#' | `topidx` | Classic model: index classes, columns `index` and `area` | ln(m); fraction |
#' | `unit_tab` | Dynamic model: table of HRUs, from `build_hrus()` | see below |
#' | `W_units` | Dynamic model: share of each HRU's outflow going to each other HRU | fraction |
#' | `W_river` | Dynamic model: share of each HRU's outflow going to the river | fraction |
#'
#' @section Parameters:
#' | Name | Meaning | Units | Model |
#' |---|---|---|---|
#' | `m` | Decay of transmissivity as the soil dries | m | both |
#' | `lnTe` | Log of saturated soil transmissivity | ln(m^2/h) | both |
#' | `SrMax` | Root zone capacity, its largest possible deficit | m | both |
#' | `Sr0` | Root zone deficit at the start | m | both |
#' | `td` | Unsaturated zone delay per metre of deficit | h/m | both |
#' | `k0` | Surface infiltration capacity; `Inf` turns infiltration excess off | m/h | both |
#' | `qs0` | Streamflow at the start, used to find `Sbar0` | m/h | classic |
#' | `h` | Time-area histogram for routing; `1` means no routing | fractions summing to 1 | classic |
#' | `S0` | Saturated zone deficit at the start, one value or one per HRU | m | dynamic |
#' | `h` | Time-area histogram for routing; `1` mean routing is turned off| fractions sum to 1| both
#' | `vr` | Channel flow velocity, used by [make_h()] | m/h | both |
#' | `profile` | Transmissivity profile: exponential, bounded, power or double | - | dynamic |
#' | `Dmax` | Maximum deficit, where lateral flow stops (bounded, power) | m | dynamic |
#' | `n` | Power-law exponent (power) | - | dynamic |
#' | `m2`, `share` | Slow-layer decay and fast-layer share (double) | m; fraction | dynamic |
#'
#' @section The HRU table (unit_tab):
#' | Column | Meaning | Units |
#' |---|---|---|
#' | `unit` | HRU number: ((band - 1) x n_ti + (class - 1)) x n_lc + landcover | - |
#' | `band` | Distance band from the river; 1 is nearest | - |
#' | `class` | Topographic index class; 1 is driest | - |
#' | `index` | Mean topographic index | ln(m) |
#' | `area` | Fraction of the catchment | fraction |
#' | `tanb` | Mean slope | m/m |
#' | `cells` | Number of cells | - |
#' | `n_out` | Number of cells draining out of the HRU | - |
#' | `L` | Hillslope length water crosses to leave: cells / n_out x cell size | m |
#' | `landcover`| Land cover group; 1 if not land cover used| - |
#'
#'
#' @section Internal state:
#' | Name | Meaning | Units | Shape | Measured as |
#' |---|---|---|---|---|
#' | `lambda` | Area-weighted mean topographic index (classic) | ln(m) | one value | - |
#' | `Sbar` | Mean saturation deficit (classic) | m | one value | deficit |
#' | `S` | Saturation deficit: local (classic) or per HRU (dynamic) | m | one per class or HRU | deficit |
#' | `Srz` | Root zone deficit | m | one per class or HRU | deficit |
#' | `Suz` | Water in the unsaturated zone | m | one per class or HRU | storage |
#' | `surf_in` | Surface water on its way into each HRU (dynamic) | m | one per HRU | storage |
#'
#' @section Fluxes within a time step:
#' | Name | Meaning | From - to |
#' |---|---|---|
#' | `fex` | Infiltration excess overland flow | rain - surface |
#' | `drain` | Overflow from the root zone | root zone - unsaturated zone |
#' | `quz` | Drainage to the water table | unsaturated zone - saturated zone |
#' | `excess` | Water beyond a class's or HRU's local deficit | unsaturated zone - surface |
#' | `Ea` | Actual evapotranspiration | root zone - air |
#' | `qb` | Baseflow (classic) | saturated zone - river |
#' | `r` | Water arriving at an HRU's saturated zone: `quz` plus `qin` (dynamic) | - |
#' | `qout` | Lateral subsurface outflow from an HRU (dynamic) | HRU - HRUs below or river |
#' | `qin` | Lateral subsurface inflow from HRUs upslope (dynamic) | HRUs above - HRU |
#' | `rf` | Return flow: water beyond full in the saturated zone (dynamic) | saturated zone - surface |
#' | `surf` | Surface water leaving an HRU: `fex + excess + rf` (dynamic) | HRU - HRUs below or river |
#'
#' @section Outputs of run_topmodel():
#' | Column | Meaning | Units |
#' |---|---|---|
#' | `qb` | Baseflow | m per time step |
#' | `qof` | Overland flow, saturation excess plus `fex` | m per time step |
#' | `fex` | Infiltration excess part of `qof` | m per time step |
#' | `qtot` | Flow entering the channel, `qb + qof` | m per time step |
#' | `q` | Flow at the outlet, after routing | m per time step |
#' | `ea` | Actual evapotranspiration | m per time step |
#' | `sbar` | Mean saturation deficit, end of step | m |
#' | `srz` | Root zone deficit, area-weighted, end of step | m |
#' | `suz` | Unsaturated zone storage, area-weighted, end of step | m |
#'
#' @section Outputs of run_dynamic():
#' | Column | Meaning | Units |
#' |---|---|---|
#' | `qb` | Subsurface flow reaching the river | m per time step |
#' | `qof` | Surface flow reaching the river | m per time step |
#' | `qtot` | Total flow reaching the river, `qb + qof` | m per time step |
#' | `ea` | Actual evapotranspiration | m per time step |
#' | `s` | Saturated zone deficit, area-weighted, end of step | m |
#' | `srz` | Root zone deficit, area-weighted, end of step | m |
#' | `suz` | Unsaturated zone storage, area-weighted, end of step | m |
#' | `sur` | Surface water in transit between HRUs, area-weighted, end of step | m |
#'
#' @section Water balance:
#' Rain in, minus flow and evaporation out, equals the increase in storage.
#' Deficits count as start minus end; storage as end minus start.
#' * Classic: `(Sbar0 - sbar) + (Sr0 - srz) + suz`
#' * Dynamic: `(S0 - s) + (Sr0 - srz) + suz + sur`
#'
#' @section Terrain:
#' | Name | Meaning | Units |
#' |---|---|---|
#' | `a` | Upslope area per unit contour length | m |
#' | `tan β` | Local slope | m/m |
#' | `ti` | Topographic index, ln(a / tan β) | ln(m) |
#' | `min_slope` | Smallest slope allowed, to avoid dividing by zero | m/m |
#' | `river_cells` | Upslope cells needed to count as river | cells |
#' | `band_width` | Width of each distance band from the river | m |
#'
#' @section Functions:
#' * Terrain: [compute_ti()], [make_classes()], [build_hrus()],[channel_distance()], [make_h()]
#' * Unit conversion: [to_cumecs()]
#' * Classic model: [run_topmodel()], built from [mean_index()],
#'   [init_sbar()], [local_deficit()], [baseflow()] and [route_flow()]
#' * Dynamic model: [run_dynamic()], built from [lateral_kw()] and parameters by land cover with [lc_values()], [expand_pars()] and extract HRU values with [hru_states()]
#' * Shared by both: [infil_excess()], [root_zone()], [unsat_zone()]
#' * Evaluation: [nse()], [kge()], [sample_pars()], [expand_pars()], [score_pars()],[plot_dot_plot()], [glue_run()], [glue_bounds()], [plot_glue()] and [glue_eval()]
#' * Plotting outputs: [hru_raster()], [map_hru()], [animate_hru()] and [plot_storage()]
#'
#' @references
#' Beven, K. J. and Kirkby, M. J. (1979). A physically based, variable
#' contributing area model of basin hydrology. Hydrological Sciences
#' Bulletin, 24(1), 43-69.
#'
#' Beven, K., Lamb, R., Quinn, P., Romanowicz, R. and Freer, J. (1995).
#' TOPMODEL. In V. P. Singh (Ed.), Computer Models of Watershed Hydrology.
#' Water Resources Publications.
#'
#' Beven, K. and Freer, J. (2001). A dynamic TOPMODEL. Hydrological
#' Processes, 15(10), 1993-2011.
#'
#' Quinn, P., Beven, K., Chevallier, P. and Planchon, O. (1991). The
#' prediction of hillslope flow paths for distributed hydrological
#' modelling using digital terrain models. Hydrological Processes, 5(1),
#' 59-79.
"_PACKAGE"


## usethis namespace: start
#' @useDynLib topmodelR, .registration = TRUE
#' @importFrom Rcpp sourceCpp
## usethis namespace: end
NULL
