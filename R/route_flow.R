#' Route flow to the outlet
#'
#' Delays and spreads flow moving downslope to the outlet using a time-area histogram; with each time step's flow is divided over the following steps according to 'h'
#'
#' @param gen water generated each time step before routing, in m per time step
#' @param h time-area histogram, the fraction of flow arriving after hour 0, 1, 2, 3 ect.; should sum to 1
#' @return flow at the outlet each time step, in m per time step
#' @export
route_flow <- function(gen, h){
  n <- length(gen)
  out <- numeric(n)

  for (t in 1:n){
    for (k in seq_along(h)) {
      arrive <- t + k - 1
      if (arrive <= n){
        out[arrive] <- out[arrive] + h[k] * gen[t]
      }
    }
  }
  out
}
