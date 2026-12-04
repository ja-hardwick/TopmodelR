#' GLUE uncertainty bounds
#'
#' Weighted percentiles of simulated flow at each time step, from a set of
#' behavioural model runs, following the Generalised Likelihood
#' Uncertainty Estimation (GLUE) method of Beven and Binley (1992). Each
#' run is weighted by its score above the behavioural threshold, so better
#' runs count for more.
#'
#' @param sims A matrix of simulated flow: one row per time step, one
#'   column per behavioural run.
#' @param scores A score for each run (column), such as its Nash-Sutcliffe
#'   efficiency. Higher is better.
#' @param threshold The score above which a run is behavioural. Runs at or
#'   below it are dropped. Default 0.
#' @param probs The percentiles to return. Default 5%, 50% and 95%.
#' @return A matrix with one row per time step and one column per value in
#'   `probs`.
#' @references Beven, K. and Binley, A. (1992). The future of distributed
#'   models: model calibration and uncertainty prediction. Hydrological
#'   Processes, 6(3), 279-298.
#' @export
glue_bounds <- function(sims, scores, threshold = 0, probs = c(0.05, 0.5, 0.95)) {
  keep <- scores > threshold
  if (!any(keep)) stop("no runs score above the threshold")
  sims <- sims[, keep, drop = FALSE]
  w    <- scores[keep] - threshold
  w    <- w / sum(w)                                    # weights sum to 1

  out <- t(apply(sims, 1, function(x) {
    o  <- order(x)
    cw <- cumsum(w[o])                                  # cumulative weight, smallest flow first
    sapply(probs, function(p) x[o][which(cw >= p)[1]])
  }))
  colnames(out) <- paste0(probs * 100, "%")
  out
}
