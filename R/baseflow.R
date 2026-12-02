#' baseflow
#'
#' Calculates baseflow for the lumped version of TOPMODEL, from the a catchment's mean saturation deficit.
#'
#' @param Sbar Mean saturation deficit (m)
#' @param m Transmissivity decay parameter (m)
#' @param lnTe Log of saturated soil transmissivity, ln(m^2/h)
#' @param lambda Area-weighted mean topographic index, from [mean_index()]
#' @param dt Time step length (h)
#' @return Baseflow, single numeric value (m per dt)
#' @export
baseflow <- function(Sbar, m, lnTe, lambda, dt){
  Q_0 <- exp(lnTe - lambda) * dt
  Q_b <- Q_0 * exp(-Sbar/m)
  Q_b
}
