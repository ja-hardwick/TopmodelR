#' Lateral subsurface flow for one time step, solved exactly
#'
#' Calculates how much water drains laterally out of each unit during a
#' time step, and each unit's deficit at the end of it. Drainage follows
#' a * exp(-S / m), with a = T0 * tan(beta) / L, and water arriving at a
#' steady rate during the step. The equation is solved exactly over the
#' step, so the drainage rate falls as the unit empties and a unit can
#' never over-drain, however long the step.
#'
#' @param S Saturated zone deficit of each unit at the start of the step (m).
#' @param r Water arriving at each unit during the step: recharge plus
#'   inflow from upslope (m per time step).
#' @param tanb Slope of each unit, tan(beta).
#' @param L Hillslope length of each unit (m).
#' @param lnTe Log of saturated soil transmissivity, ln(m^2/h).
#' @param m Transmissivity decay parameter (m).
#' @param dt Time step length (hours).
#' @return A list with two elements, one value per unit:
#'   \describe{
#'     \item{S}{Deficit at the end of the step (m). Can be negative if
#'       more water arrives than the unit can pass on; the excess becomes
#'       return flow.}
#'     \item{qout}{Lateral outflow during the step (m per time step).}
#'   }
#' @export
lateral_kw <- function(S, r, tanb, L, lnTe, m, dt) {
  a    <- exp(lnTe) * tanb / L          # drainage rate when saturated, per hour
  rate <- r / dt                        # water arriving, as a rate per hour
  u0   <- exp(S / m)

  # Exact solution in u = exp(S / m). Written with expm1() so a tiny
  # inflow doesn't subtract two huge, nearly equal numbers.
  x  <- rate * dt / m
  u1 <- ifelse(rate > 0,
               u0 * exp(-x) + a * (-expm1(-x)) / rate,
               u0 + a * dt / m)

  S1   <- m * log(u1)                   # deficit at the end of the step
  qout <- S1 - S + r                    # what drained: change in deficit plus what arrived
  list(S = S1, qout = qout)
}
