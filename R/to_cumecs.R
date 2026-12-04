#' Convert flow from depth per time step to cubic metres per second
#'
#' @param q Flow as a depth over the catchment per time step (m), as returned
#'   by [run_topmodel()] and [run_dynamic()].
#' @param area Catchment area (km^2).
#' @param dt Length of the time step (hours).
#'
#' @return Flow in m^3/s.
#' @export
to_cumecs <- function(q, area, dt = 1) {
  q * area *1e6 / (dt * 3600)
}
