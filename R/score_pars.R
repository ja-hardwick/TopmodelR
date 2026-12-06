#' Run and score parameter sets
#'
#' Runs a model once for every parameter set and scores each simulation
#' against observed flow. Using a Monte Carlo approach to calibration and
#' GLUE: sample sets with [sample_pars()], score them here, then pass
#' the scores to [glue_run()].
#'
#' Runs that fail with an error, return the wrong length, or give `NA`
#' within `window` are scored `NA`.
#'
#' @param pars A data frame of parameter sets, one row per set.
#' @param run_fun A function that takes one row of `pars` and returns
#'   simulated flow, the same length as `obs`.
#' @param obs Observed flow.
#' @param scores A named list of scoring functions, each taking
#'   `(obs, sim)` and returning one number, e.g. `list(nse = nse, kge = kge)`.
#' @param window Time steps to score, e.g. to leave out a warm-up period.
#'   Defaults to all of them.
#' @param cores Number of cores. Parallel runs are not available on
#'   Windows, where it always uses 1.
#' @param progress If `TRUE`, print how many runs are done after each
#'   batch (one batch is `cores` runs).
#' @return `pars` with one extra column per score, in the original order.
#' @examples
#' # A synthetic model: flow is the parameter times a rising line
#' obs  <- 2 * (1:10)
#' run  <- function(p) p$a * (1:10)
#' pars <- data.frame(a = c(1, 2, 3))
#' score_pars(pars, run, obs, scores = list(nse = nse, kge = kge))
#'
#' @export
score_pars <- function(pars, run_fun, obs, scores = list(nse = nse),
                       window = NULL, cores = 1, progress = FALSE) {
  if (is.null(names(scores)) || any(names(scores) == ""))
    stop("scores must be a named list of functions, e.g. list(nse = nse)")
  if (is.null(window)) window <- seq_along(obs)
  if (.Platform$OS.type == "windows") cores <- 1

  na <- stats::setNames(rep(NA_real_, length(scores)), names(scores))

  one_run <- function(i){
    sim <- tryCatch(run_fun(pars[i, , drop = FALSE]), error = function(e) NULL)
    if (is.null(sim) || length(sim) != length(obs) || anyNA(sim[window])) return(na)
    vapply(scores, function(f) f(obs[window], sim[window]), numeric(1))
  }
  # Run in batches of `cores`, so progress can be reported between batches
  n       <- nrow(pars)
  batches <- split(seq_len(n), ceiling(seq_len(n) / cores))
  start   <- Sys.time()
  res     <- vector("list", n)

  for (b in batches) {
    res[b] <- parallel::mclapply(b, one_run, mc.cores = cores)
    if (progress) {
      el <- format(round(difftime(Sys.time(), start, units = "mins"), 1))
      message(max(b), " / ", n, " done (", el, ")")
    }
  }

  bad <- !vapply(res, is.numeric, logical(1))       # workers that died
  if (any(bad)) {
    warning(sum(bad), " runs failed in a worker and are scored NA")
    res[bad] <- list(na)
  }

  cbind(pars, do.call(rbind, res))
}
