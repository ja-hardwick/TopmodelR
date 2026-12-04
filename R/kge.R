#' Kling-Gupta efficiency
#'
#' Measures how well simulated flow matches observed flow by combining
#' correlation (timing and shape), variability and volume bias. Unlike
#' [nse()], it penalises a volume error directly, whatever the timing.
#' Hours where either series is missing are skipped.
#'
#' @param obs Observed flow.
#' @param sim Simulated flow, the same length as `obs`.
#' @return A single number. 1 is a perfect match.
#'
#' @references Gupta, H. V., Kling, H., Yilmaz, K. K. and Martinez, G. F.
#'   (2009). Decomposition of the mean squared error and NSE performance
#'   criteria: implications for improving hydrological modelling.
#'   *Journal of Hydrology*, 377, 80-91.
#'@export
kge <- function(obs, sim){
  ok <- !is.na(obs) & !is.na(sim)
  obs <- obs[ok]
  sim <- sim[ok]
  r <- stats::cor(obs, sim)
  a <- stats::sd(sim)/stats::sd(obs)
  b <- mean(sim)/mean(obs)
  1 - sqrt((r -1)^2 + (a - 1)^2 + (b - 1)^2)
}
