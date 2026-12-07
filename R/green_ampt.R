#' Calculates Green-Ampt infiltration capacity
#'
#' Infiltration capacity after `F` meters have infiltrated, for a soil whose hydraulic conductivity decreases exponentially with depth (assumed in TOPMODEL).
#'
#' @param F Cumulative infiltration per storm event (m), m > 0
#' @param k0 Surface saturated hydraulic conductivity (m/h)
#' @param psi Wetting front suction (m)
#' @param dtheta Moisture deficit across the wetting front
#' @param m Transmissivity decay parameter (m)
#' @return Infiltration capacity (m/h)
#' @export
ga_capacity <- function(F, k0, psi, dtheta, m){
  k0 * (psi * dtheta + F)/ m / expm1(F/m)
}

#' Green-Ampt infiltration over one time step, per HRU
#'
#' Splits the step into `n_sub` sub-steps. In each, the water arriving (rain
#' plus run-on) infiltrates up to the current capacity; the rest is
#' infiltration excess. `k0 = Inf` means everything infiltrates.
#'
#' @param F Cumulative infiltration this event at the start of the step (m).
#' @param water Water arriving this step (m), spread evenly over the step.
#' @param k0,psi,dtheta,m Green-Ampt parameters (see [ga_capacity()]).
#' @param dt Time step (h).
#' @param n_sub Number of sub-steps.
#' @return A list: infil (m), fex (infiltration excess, m), F (end of step, m).
#' @export
ga_step <- function(F, water, k0, psi, dtheta, m, dt, n_sub = 20) {
  h     <- dt / n_sub
  rate  <- water / dt                                   # m/h arriving
  infil <- 0 * water
  if (all(water <= 0)) return(list(infil = infil, fex = water - infil, F = F))

  cap <- function(Fx) {                                 # capacity, with k0 = Inf meaning no limit
    c <- ga_capacity(Fx, k0, psi, dtheta, m)
    c[is.infinite(k0) | is.nan(c)] <- Inf
    c
  }

  for (j in seq_len(n_sub)) {
    di  <- rate * h                                     # first try: all the water infiltrates
    lim <- di > h * cap(F + di)                         # too much for the capacity at the end?
    if (any(lim)) {                                     # then solve di = h * cap(F + di) by bisection
      lo <- 0 * di; hi <- di
      for (k in 1:40) {
        mid <- (lo + hi) / 2
        too_much <- mid > h * cap(F + mid)
        hi <- ifelse(lim & too_much,  mid, hi)
        lo <- ifelse(lim & !too_much, mid, lo)
      }
      di[lim] <- lo[lim]
    }
    F     <- F + di
    infil <- infil + di
  }
  list(infil = infil, fex = water - infil, F = F)
}
