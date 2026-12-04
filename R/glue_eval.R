#' Evaluation of GLUE
#'
#' Evaluates how well GLUE uncertainity band from [glue_bounds()] or [glue_run()] matches observed values.
#'@param bounds Matrix of quantiles, one row per time step, as returned by
#'   [glue_bounds()] (or the `bounds` element of [glue_run()]).
#'@param obs Observed flow, one value per time step.
#'@param window Time steps to evaluate, e.g. to leave out a warm-up period.
#'   Defaults to all of them.
#'@param lower,upper Names of the columns that make the band.
#'
#'@return A named vector:
#'   * `containment`: the containment ratio, the fraction of observations
#'     inside the band. For a 5-95% band the nominal value is 0.9.
#'   * `above`, `below`: the fractions above the upper and below the lower
#'     edge.
#'   * `volume`: total median flow divided by total observed flow (1 is
#'     unbiased); `NA` if `bounds` has no `"50%"` column.
#'
#'@references Beven, K. and Binley, A. (1992). The future of distributed
#'   models: model calibration and uncertainty prediction. *Hydrological
#'   Processes*, 6, 279-298.
#'@examples
#' b <- cbind("5%" = c(1, 1, 1, 1), "50%" = c(2, 2, 2, 2), "95%" = c(3, 3, 3, 3))
#' obs <- c(2, 4, 0.5, 2)       # inside, above, below, inside
#' glue_eval(b, obs)
#'
#' @export
glue_eval <- function(bounds, obs, window = NULL,
                      lower = "5%", upper = "95%") {
  if (is.null(window)) window <- seq_along(obs)
  ok <- window[!is.na(obs[window])]

  o     <- obs[ok]
  above <- o > bounds[ok, upper]
  below <- o < bounds[ok, lower]

  volume <- if ("50%" %in% colnames(bounds)) sum(bounds[ok, "50%"]) / sum(o) else NA

  c(containment = mean(!above & !below),
    above       = mean(above),
    below       = mean(below),
    volume      = volume)
}
