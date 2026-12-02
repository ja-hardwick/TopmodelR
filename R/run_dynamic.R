run_dynamic <- function(rain, ETp, unit_tab, W_units, W_river,
                        S0, Sr0, SrMax, m, lnTe, td, dt, k0 = Inf) {

  n_steps <- length(rain)
  n_u     <- nrow(unit_tab)
  area    <- unit_tab$area

  # Working values: one per unit
  S   <- rep(S0,  length.out = n_u)     # saturated zone deficit
  Srz <- rep(Sr0, length.out = n_u)     # root zone deficit
  Suz <- rep(0,   n_u)                  # unsaturated zone storage
  surf_in <- rep(0, n_u)

  # Records: one per time step
  qb  <- numeric(n_steps)   # subsurface flow reaching the river
  qof <- numeric(n_steps)   # overland flow: infiltration excess + saturation excess + return flow
  ea  <- numeric(n_steps)
  s   <- numeric(n_steps)   # area-weighted saturated deficit
  srz <- numeric(n_steps)
  suz <- numeric(n_steps)
  sur <- numeric(n_steps)

  ord <- unit_order(W_units)

  for (t in 1:n_steps) {
    ie <- infil_excess(rain = rain[t] + surf_in, k0 = k0, dt = dt)
    rz <- root_zone(Srz = Srz, infil = ie$infil, ETp = ETp[t], SrMax = SrMax)
    uz <- unsat_zone(Suz = Suz, drain = rz$drain, S = S, td = td, dt = dt)

    # Lateral flow: units in order, top of the hillslope down
    qin  <- rep(0, n_u)        # inflow, filled in as upslope units drain
    qout <- rep(0, n_u)
    for (i in ord) {
      r  <- uz$quz[i] + qin[i]                       # everything arriving at unit i this step
      kw <- lateral_kw(S = S[i], r = r, tanb = unit_tab$tanb[i], L = unit_tab$L[i],
                       lnTe = lnTe, m = m, dt = dt)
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
    qof[t] <- ex_s$q_river
    ea[t]  <- sum(rz$Ea * area)
    s[t]   <- sum(S * area)
    srz[t] <- sum(Srz * area)
    suz[t] <- sum(Suz * area)
  }

  data.frame(qb = qb, qof = qof, qtot = qb + qof,
             ea = ea, s = s, srz = srz, suz = suz,
             sur = sur)
}
