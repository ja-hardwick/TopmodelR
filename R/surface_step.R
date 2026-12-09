#' Exact linear store over one time step
#'
#' Store `S0` with inflow `I` spread evenly over the step, emptying at rate
#' `k`; `x = k * dt`. Returns the store at the end of the step.
#' @keywords internal
#' @noRd
lin_res <- function(S0, I, x) {
  if (is.infinite(x)) return(0)
  S0 * exp(-x) + I * (-expm1(-x)) / x
}

#' Surface water for one time step: stores emptying at a set speed
#'
#' Each HRU has two surface stores, emptying at speed `vsf` across the HRU's
#' effective length `L`. Water made in the HRU (local store) crosses half the
#' HRU on average, so empties at `2 * vsf / L`; water arriving from upslope
#' (through store) crosses all of it, so empties at `vsf / L`. Water leaving
#' an HRU joins the through store of the HRUs below it in the same step, top
#' of the hillslope down. The mean time to cross a hillslope is then about
#' length / (2 * vsf) for water made evenly over it, whatever the number of
#' HRUs.
#'
#' @param Sl,St Local and through stores at the start of the step (m).
#' @param I Surface water made in each HRU during the step (m).
#' @param ord HRU order, top of the hillslope first (1-based).
#' @param W_units,W_river Flow shares, as from [build_hrus()].
#' @param area HRU area shares.
#' @param L HRU effective lengths (m).
#' @param vsf Surface flow speed (m per hour); one value or one per HRU.
#'   `Inf` sends all surface water to the river in the same step.
#' @param dt Time step (hours).
#' @return A list: `Sl`, `St` (stores at the end of the step), `qout`
#'   (outflow of each HRU, m) and `q_river` (area-weighted flow reaching the
#'   river, m).
#' @keywords internal
#' @noRd
surface_step <- function(Sl, St, I, ord, W_units, W_river, area, L, vsf, dt) {
  n_u <- length(Sl)
  vsf <- rep(vsf, length.out = n_u)
  if (any(vsf <= 0)) stop("`vsf` must be positive (use Inf for instant)")
  qin  <- numeric(n_u)
  qout <- numeric(n_u)

  for (i in ord) {
    xt  <- vsf[i] * dt / L[i]                 # through water: a full crossing
    xl  <- 2 * xt                             # local water: half a crossing on average
    Sl1 <- lin_res(Sl[i], I[i],   xl)
    St1 <- lin_res(St[i], qin[i], xt)
    qout[i] <- (Sl[i] + I[i] - Sl1) + (St[i] + qin[i] - St1)
    Sl[i] <- Sl1
    St[i] <- St1

    # Send it to the HRUs below, in this same step
    w <- W_units[i, ]
    j <- which(w > 0)
    if (length(j)) qin[j] <- qin[j] + qout[i] * area[i] * w[j] / area[j]
  }

  list(Sl = Sl, St = St, qout = qout, q_river = sum(qout * area * W_river))
}
