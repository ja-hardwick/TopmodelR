#' Run behavioral parameter sets and make GLUE bounds
#'
#' Runs every behavioral parameter set (score above `threshold`) through a model and returns weighted uncertainty bounds with [glue_bounds()]. This
#' covers the prediction steps of GLUE: the parameter sets must already have been sampled and scored.
#'
#' @param pars A data frame of parameter sets, one row per set.
#' @param scores Each set's goodness of fit (for example from [nse()] or
#'   [kge()]), one per row of `pars`.
#' @param run_fun A function that takes one row of `pars` and returns a
#'   vector of simulated flow. Every run must return the same length.
#' @param threshold Score a set must exceed to be behavioural.
#' @param probs Percentiles to return, passed to [glue_bounds()].
#' @param cores Number of cores to run on. Parallel runs are not available on
#'   Windows, where it always uses 1.
#'
#' @return A list with `n`, the number of behavioural sets, and `bounds`, the
#'   matrix returned by [glue_bounds()].
#'
#' @references Beven, K. and Binley, A. (1992). The future of distributed
#'   models: model calibration and uncertainty prediction. *Hydrological
#'   Processes*, 6, 279-298.
#'
#' @export
glue_run <- function(pars, scores, run_fun, threshold = 0,
                     probs = c(0.05, 0.5, 0.95), cores = 1) {
  if (length(scores) != nrow(pars)) stop("need one score per parameter set")
  if (.Platform$OS.type == "windows") cores <- 1

  keep <- !is.na(scores) & scores > threshold
  if (!any(keep)) stop("no runs score above the threshold")
  behav <- pars[keep, , drop = FALSE]

  sims <- parallel::mclapply(seq_len(nrow(behav)),
                             function(i) run_fun(behav[i, , drop = FALSE]),
                             mc.cores = cores)
  sims <- do.call(cbind, sims)            # one column per run

  list(n = nrow(behav),
       bounds = glue_bounds(sims, scores[keep], threshold = threshold, probs = probs))
}
