#' Water balance of a dynamic model run
#'
#' Splits the rain over a run into evapotranspiration, flow and change in
#' storage, measured from the end of the first time step (so the starting
#' states are not needed). The `error` should be close to zero.
#'
#' @param out Output of [run_dynamic()].
#' @param rain The rainfall used for the run (m per time step).
#'
#' @return A named vector of totals over the run (m):
#'   * `rain`: rainfall.
#'   * `et`: actual evapotranspiration.
#'   * `flow`: flow reaching the river, before channel routing (`qtot`).
#'   * `storage`: change in water stored (positive means the catchment got wetter).
#'   * `interception`: rain evaporated from the canopy (`ec`); 0 without interception
#'   * `error`: `rain - et - flow - storage`, which should be about 0.
#' @export
water_balance <- function(out, rain) {
  if (length(rain) != nrow(out)) stop("rain must have one value per time step of out")
  n    <- nrow(out)
  keep <- 2:n                                          # measured from the end of step 1
  col  <- function(x) if (is.null(out[[x]])) rep(0, n) else out[[x]]   # older outputs: 0

  store <- -out$s - out$srz + out$suz + out$sur + col("sc")   # water held, up to a constant

  b <- c(rain         = sum(rain[keep]),
         et           = sum(out$ea[keep]),
         interception = sum(col("ec")[keep]),
         flow         = sum(out$qtot[keep]),
         storage      = store[n] - store[1])
  c(b, error = unname(b["rain"] - b["et"] - b["interception"] - b["flow"] - b["storage"]))
}
