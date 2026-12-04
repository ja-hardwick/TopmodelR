#' Sample parameter sets for Monte Carlo calibration
#'
#' Draws `n` random parameter sets, each parameter sampled independently between a lower and upper limit.
#' Parameters listed in `log` are sampled evenly on a log scale (log-uniform), which suits parameters spanning orders of magnitude;
#' the rest are sampled uniformly.
#'
#' @param n Number of parameter sets.
#' @param ... Named ranges, one per parameter, each a vector of two numbers:
#'   lower and upper limit, e.g. `m = c(0.001, 0.05)`.
#' @param log Names of the parameters to sample log-uniformly. Their limits
#'   must be positive.
#' @param seed Optional random seed, for a repeatable sample. Though note that this
#'   sets R's random seed for the rest of the session too.
#'
#' @return A data frame with one row per parameter set and one column per
#'   parameter, ready for [glue_run()].
#'
#' @examples
#' pars <- sample_pars(100,
#'   m     = c(0.001, 0.05),
#'   SrMax = c(0.005, 0.1),
#'   lnTe  = c(-2, 6),
#'   log   = c("m", "SrMax"),
#'   seed  = 1)
#' head(pars)
#'
#' @export
sample_pars <- function(n, ..., log = character(0), seed = NULL) {
  ranges <- list(...)

  if (is.null(names(ranges)) || any(names(ranges) == ""))
    stop("every range needs a name, e.g. m = c(0.001, 0.05)")

  if (any(lengths(ranges) != 2))
    stop("each range needs two numbers: lower and upper")
  if (any(vapply(ranges, function(r) r[1] >= r[2], logical(1))))
    stop("each range must have lower < upper")

  if (!all(log %in% names(ranges)))
    stop("these log parameters have no range: ",
         paste(setdiff(log, names(ranges)), collapse = ", "))
  if (any(vapply(ranges[log], function(r) r[1] <= 0, logical(1))))
    stop("log-uniform parameters need positive limits")

  if (!is.null(seed)) set.seed(seed)
  cols <- lapply(names(ranges), function(p) {
    r <- ranges[[p]]
    if (p %in% log) exp(stats::runif(n, log(r[1]), log(r[2])))
    else stats::runif(n, r[1], r[2])
  })
  names(cols) <- names(ranges)
  as.data.frame(cols)
}
