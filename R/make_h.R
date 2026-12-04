#' Time-area histogram for channel routing
#'
#' Calculates each cell's distance along the river to the outlet into a travel time and what fraction arrives after a given time step. Outputs are used in [route_flow()], [run_topmodel()] or [run_dynamic()].
#'
#' @param dist Distance to the outlet for each cell (m)
#' @param vr Channel flow velocity (m/h)
#' @param dt Time step length (h)
#' @return Fraction of catchment arriving after given time step, summing to 1
#' @export
make_h <- function(dist, vr, dt) {
  dist   <- dist[!is.na(dist)]                   # cells inside the catchment
  steps  <- floor(dist / vr / dt)                # delay of each cell, in whole time steps
  counts <- tabulate(steps + 1)                  # cells with delay 0, 1, 2 ...
  counts / sum(counts)                           # fraction of the catchment in each
}
