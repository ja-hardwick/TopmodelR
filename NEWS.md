# topmodelR (development version)

# topmodelR 0.1.0

eek...first release!.

## TOPMODEL implementation:  

* `run_topmodel()`: classic TOPMODEL (Beven and Kirkby, 1979).
* `run_dynamic()`: a dynamic, spatially distributed TOPMODEL after Beven and
  Freer (2001), with HRUs, kinematic-wave lateral flow, multiple flow
  directions, surface flow between HRUs and channel routing.
* `build_hrus()` builds HRUs from a DEM by distance from the river,
  topographic index class and land use.

## Calibration and uncertainty:

* `sample_pars()`, `expand_pars()` and `score_pars()` for Monte Carlo
  calibration, with `nse()` and `kge()`.
* GLUE (Beven and Binley, 1992): `glue_run()`, `glue_bounds()`,
  `glue_eval()`, `plot_glue()` and `plot_dotty()`.

## Outputs:

* Per-HRU states (`run_dynamic(keep_hru = TRUE)`, `hru_states()`), with
  maps and animations (`map_hru()`, `animate_hru()`) and `plot_storage()`.
* `to_cumecs()` and `from_cumecs()`.

## Data:

* `greta`: hourly rainfall and flow for the River Greta, with a DEM and
  CORINE land cover in `inst/extdata`.

## Changes to defaults in `build_hrus()`:

* `ti_breaks = "quantile"` is now the default: each topographic index class
  holds about the same number of hillslope cells. 
* `separate_river = TRUE` is now the default: river cells are no longer
  part of the hillslope HRUs, and rain on the river goes straight to the
  outlet. Use `separate_river = FALSE` for the previous behaviour.
* HRUs are now repeatable (`seed`), and every catchment cell is modelled,
  including cells at the catchment edge.
