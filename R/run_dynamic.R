#' Run the dynamic, spatially distributed TOPMODEL
#'
#' Simulates catchment streamflow with the catchment split into
#' hydrological response units (HRUs). Each HRU has its own root zone,
#' unsaturated zone and saturated zone. Water flows between HRUs
#' downslope, both underground (solved exactly each step) and over the
#' surface, where it can soak back in. After Beven and Freer (2001).
#'
#' @param rain Rainfall, one value per time step (m per time step).
#' @param ETp Potential evapotranspiration, one value per time step
#'   (m per time step).
#' @param unit_tab The HRU table, from [build_hrus()].
#' @param W_units Share of each HRU's outflow going to each other HRU,
#'   from [build_hrus()].
#' @param W_river Share of each HRU's outflow going to the river, from
#'   [build_hrus()].
#' @param S0 Saturated zone deficit at the start (m): one value, or one
#'   per HRU.
#' @param Sr0 Root zone deficit at the start (m).
#' @param SrMax Root zone capacity, its largest possible deficit (m).
#' @param m Transmissivity decay parameter (m).
#' @param lnTe Log of saturated soil transmissivity, ln(m^2/h).
#' @param td Unsaturated zone delay per metre of deficit (h/m).
#' @param dt Time step length (hours).
#' @param k0 Surface infiltration capacity (m/h). Default `Inf`, meaning
#'   no infiltration excess.
#' @param h Time-area histogram for channel routing, Default `1`, meaning no routing.
#' @param keep_hru If `TRUE`, also keep every HRU's states at every time
#'   step. Get them with [hru_states()]. Off by default to save memory.
#' @param infiltration How infiltration is calculated can use either `constant` or `green_ampt`
#' @param psi Wetting front suction (m)
#' @param dtheta Moisture deficit across the wetting front
#' @param ga_reset Hours without rain after which a new infiltration event starts, default `6` hours to match orginal TOPMODEL set to `1` hour
#' @param n_sub Sub-steps per time step for the Green-Ampt calculation
#' @return A data frame with one row per time step, all area-weighted
#'   over the catchment:
#'   \describe{
#'     \item{qb}{Subsurface flow reaching the river (m per time step).}
#'     \item{qof}{Surface flow reaching the river, plus rain falling directly
#'       on river cells when HRUs do not cover the whole catchment
#'       (m per time step).}
#'     \item{qtot}{Total flow reaching the river, `qb + qof`.}
#'     \item{ea}{Actual evapotranspiration (m per time step).}
#'     \item{s}{Saturated zone deficit, end of step (m).}
#'     \item{srz}{Root zone deficit, end of step (m).}
#'     \item{suz}{Unsaturated zone storage, end of step (m).}
#'     \item{sur}{Surface water in transit between HRUs, end of step (m).}
#'     \item{q}{Flow at the outlet, after channel routing (m per time step).}
#'   }
#' @export
run_dynamic <- function(rain, ETp, unit_tab, W_units, W_river,
                        S0, Sr0, SrMax, m, lnTe, td, dt, k0 = Inf, h = 1,
                        keep_hru = FALSE, infiltration = c("constant", "green_ampt"),
                        psi = 0.1, dtheta = 0.3, ga_reset = 6, n_sub = 20) {

  infiltration <- match.arg(infiltration)
  n_steps <- length(rain)
  n_u     <- nrow(unit_tab)
  area    <- unit_tab$area
  river_ar <- max(0, 1 - sum(area))

  # Working values: one per unit
  S   <- rep(S0,  length.out = n_u)     # saturated zone deficit
  Suz <- rep(0,   n_u)                  # unsaturated zone storage
  surf_in <- rep(0, n_u)
  F_inf <- rep(0, n_u)
  dry <- rep(0, n_u)

  # Parameters: a value for either all HRUs or one per HRU
  SrMax <- rep(SrMax, length.out = n_u)
  Srz <- pmin(rep(Sr0, length.out = n_u), SrMax)
  m     <- rep(m, length.out = n_u)
  lnTe  <- rep(lnTe, length.out = n_u)
  td    <- rep(td, length.out = n_u)
  k0    <- rep(k0, length.out = n_u)
  psi <- rep(psi, length.out = n_u)
  dtheta <- rep(dtheta, length.out = n_u)

  # One per time step
  qb  <- numeric(n_steps)   # subsurface flow reaching the river
  qof <- numeric(n_steps)   # overland flow: infiltration excess + saturation excess + return flow
  ea  <- numeric(n_steps)
  s   <- numeric(n_steps)   # area-weighted saturated deficit
  srz <- numeric(n_steps)
  suz <- numeric(n_steps)
  sur <- numeric(n_steps)

  if(keep_hru){
    S_hru <- matrix(NA_real_, n_steps, n_u)
    Srz_hru <- matrix(NA_real_, n_steps, n_u)
    Suz_hru <- matrix(NA_real_, n_steps, n_u)
  }

  ord <- unit_order(W_units)

  for (t in 1:n_steps) {
    water <- rain[t] + surf_in
    if(infiltration == "constant"){
      ie <- infil_excess(rain = rain[t] + surf_in, k0 = k0, dt = dt)
    }else{
      ga <- ga_step(F_inf, water, k0, psi, dtheta, m, dt, n_sub)
      ie <- list(infil = ga$infil, fex = ga$fex)
      dry <- ifelse(water > 0, 0, dry + dt)
      F_inf <- ifelse(dry >= ga_reset, 0, ga$F)
    }

    rz <- root_zone(Srz = Srz, infil = ie$infil, ETp = ETp[t], SrMax = SrMax)
    uz <- unsat_zone(Suz = Suz, drain = rz$drain, S = S, td = td, dt = dt)

    # Lateral flow: units in order, top of the hillslope down
    qin  <- rep(0, n_u)        # inflow, filled in as upslope units drain
    qout <- rep(0, n_u)
    for (i in ord) {
      r  <- uz$quz[i] + qin[i]                       # everything arriving at unit i this step
      kw <- lateral_kw(S = S[i], r = r, tanb = unit_tab$tanb[i], L = unit_tab$L[i],
                       lnTe = lnTe[i], m = m[i], dt = dt)
      S[i]    <- kw$S
      qout[i] <- kw$qout

      # Send unit i's outflow to the units below it
      vol <- qout[i] * area[i]
      qin <- qin + vol * W_units[i, ] / area
    }

    q_river <- sum(qout * area * W_river)
    rf <- pmax(0, -S)
    surf    <- ie$fex + uz$excess + rf
    ex_s    <- exchange(qout = surf, area = area, W_units = W_units, W_river = W_river)
    surf_in <- ex_s$qin
    sur[t] <- sum(surf_in * area)
    S  <- pmax(0, S)

    Srz <- rz$Srz
    Suz <- uz$Suz

    qb[t]  <- q_river
    qof[t] <- ex_s$q_river + rain[t] * river_ar
    ea[t]  <- sum(rz$Ea * area)
    s[t]   <- sum(S * area)
    srz[t] <- sum(Srz * area)
    suz[t] <- sum(Suz * area)

    if (keep_hru) {
      S_hru[t, ]   <- S
      Srz_hru[t, ] <- Srz
      Suz_hru[t, ] <- Suz
    }
  }
  q <- route_flow(gen = qb + qof, h = h)

  out <- data.frame(qb = qb, qof = qof, qtot = qb + qof,
             ea = ea, s = s, srz = srz, suz = suz,
             sur = sur, q = q)

  if (keep_hru) attr(out, "hru") <- list(S = S_hru, Srz = Srz_hru, Suz = Suz_hru)
  out
}
