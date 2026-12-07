#' Relative transmissivity for a storage deficit
#'
#' T / T0 for each transmissivity profile. Deficits below zero (saturated)
#' are treated as zero, so T / T0 is at most 1.
#'
#' @param D Storage deficit (m).
#' @param profile `"exponential"`, `"power"`, `"bounded"` or `"double"`.
#' @param m Decay parameter (m): exponential, bounded, and the fast layer of
#'   double.
#' @param n Power-law exponent (1 = linear, 2 = parabolic).
#' @param Dmax Maximum deficit (m), where T reaches zero (power, bounded).
#' @param m2 Decay parameter of the slow layer (m) (double).
#' @param share Share of T0 in the fast layer (double), 0-1.
#' @return T / T0, between 0 and 1.
#' @noRd
transmissivity <- function(D, profile = c("exponential", "power", "bounded", "double"),
                           m, n = 2, Dmax = NULL, m2 = NULL, share = 0.5) {
  profile <- match.arg(profile)
  if (profile %in% c("power", "bounded") && is.null(Dmax))
    stop("the '", profile, "' profile needs `Dmax`")
  if (profile == "double" && is.null(m2))
    stop("the 'double' profile needs `m2`")
  tr_fd(D, profile, m, n, Dmax, m2, share)$f
}

#' Transmissivity and its slope, without checks
#'
#' The arithmetic behind `transmissivity()`, also returning d(T/T0)/dD for
#' Newton's method. No argument checks, so it is fast enough to call
#' inside the time loop.
#'
#' @return A list with `f` (T / T0) and `df` (its slope with deficit, 1/m).
#' @noRd
tr_fd <- function(D, profile, m, n, Dmax, m2, share) {
  D <- pmax(D, 0)
  if (profile == "exponential") {
    f <- exp(-D / m)
    list(f = f, df = -f / m)
  } else if (profile == "power") {
    x <- pmax(0, 1 - D / Dmax)
    list(f = x^n, df = -n / Dmax * x^(n - 1))
  } else if (profile == "bounded") {
    b <- -expm1(-Dmax / m)
    e <- exp(-D / m)
    list(f  = pmax(0, (e - exp(-Dmax / m)) / b),
         df = ifelse(D < Dmax, -e / (m * b), 0))
  } else {
    e1 <- exp(-D / m)
    e2 <- exp(-D / m2)
    list(f  = share * e1 + (1 - share) * e2,
         df = -share / m * e1 - (1 - share) / m2 * e2)
  }
}

#' Lateral subsurface flow for one time step, any transmissivity profile
#'
#' Solves dS/dt = a f(S) - r/dt, with a = T0 tan(beta) / L and f from
#' `transmissivity()`, using implicit sub-steps. Each sub-step is solved by
#' Newton's method inside a bracket, falling back to bisection if a Newton
#' step leaves the bracket. A unit can never over-drain, and for the power
#' and bounded profiles the deficit can never pass `Dmax`.
#'
#' @inheritParams lateral_kw
#' @param n_sub Number of implicit sub-steps.
#' @param profile,n,Dmax,m2,share Profile settings, as `transmissivity()`.
#' @param tol Convergence tolerance on the deficit (m).
#' @return A list with `S` (deficit at the end of the step, m) and `qout`
#'   (lateral outflow, m per time step), one value per unit.
#' @noRd
#' Lateral subsurface flow for one time step, any transmissivity profile
#'
#' Solves dS/dt = a f(S) - r/dt, with a = T0 tan(beta) / L and f from
#' `transmissivity()`, using implicit sub-steps. Each sub-step is solved by
#' Newton's method inside a bracket, falling back to bisection if a Newton
#' step leaves the bracket. A unit can never over-drain, and for the power
#' and bounded profiles the deficit can never pass `Dmax`.
#'
#' @inheritParams lateral_kw
#' @param n_sub Number of implicit sub-steps.
#' @param profile,n,Dmax,m2,share Profile settings, as `transmissivity()`.
#' @param tol Convergence tolerance on the deficit (m).
#' @return A list with `S` (deficit at the end of the step, m) and `qout`
#'   (lateral outflow, m per time step), one value per unit.
#' @noRd
lateral_step <- function(S, r, tanb, L, lnTe, dt, n_sub = 20,
                         profile = "exponential", m, n = 2, Dmax = NULL,
                         m2 = NULL, share = 0.5, tol = 1e-12) {
  ah <- exp(lnTe) * tanb / L * dt / n_sub   # most that can drain in one sub-step
  rs <- r / n_sub                           # water arriving in each sub-step
  S0 <- S

  for (k in seq_len(n_sub)) {
    lo <- S - rs                            # nothing drains
    hi <- lo + ah                           # drains at the full saturated rate
    x  <- pmin(pmax(S, lo), hi)             # start from the current deficit
    for (i in 1:50) {
      fd   <- tr_fd(x, profile, m, n, Dmax, m2, share)
      g    <- x - S + rs - ah * fd$f        # zero at the answer
      step <- g / (1 - ah * fd$df)          # Newton step
      if (all(abs(step) <= tol)) break      # converged: keep x
      hi   <- ifelse(g > 0, x, hi)          # shrink the bracket
      lo   <- ifelse(g > 0, lo, x)
      xn   <- x - step
      out  <- xn < lo | xn > hi             # outside the bracket: bisect instead
      xn[out] <- (lo[out] + hi[out]) / 2
      x <- xn
    }
    S <- x
  }

  list(S = S, qout = S - S0 + r)            # what drained: change in deficit plus what arrived
}

#' Lateral flow for one step, bounded exponential profile, solved exactly
#'
#' The bounded profile, T0 (exp(-S/m) - c) / (1 - c) with c = exp(-Dmax/m),
#' has the same form as the exponential one with a larger drainage rate and
#' a constant extra inflow, so [lateral_kw()] solves it exactly.
#'
#' @inheritParams lateral_kw
#' @param Dmax Maximum deficit (m), where lateral flow stops.
#' @return A list with `S` and `qout`, as [lateral_kw()].
#' @noRd
lateral_bounded <- function(S, r, tanb, L, lnTe, m, Dmax, dt) {
  b     <- -expm1(-Dmax / m)                    # 1 - exp(-Dmax/m), without rounding loss
  a     <- exp(lnTe) * tanb / L
  extra <- a * exp(-Dmax / m) / b * dt          # the constant term, written as extra inflow
  kw    <- lateral_kw(S = S, r = r + extra, tanb = tanb, L = L,
                      lnTe = lnTe - log(b), m = m, dt = dt)
  list(S = kw$S, qout = kw$S - S + r)           # outflow uses the real inflow only
}
