#' Run the dynamic, spatially distributed TOPMODEL
#'
#' Simulates catchment streamflow with the catchment split into
#' hydrological response units (HRUs). Each HRU has its own root zone,
#' unsaturated zone and saturated zone. Water flows between HRUs
#' downslope, both underground (solved exactly for the exponential and
#' bounded profiles, numerically for the others) and over the surface,
#' where it can soak back in. After Beven and Freer (2001).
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
#' @param m Transmissivity decay parameter (m): the exponential profile, the
#'   bounded profile, and the fast layer of the double profile. Also sets how
#'   fast conductivity falls with depth in Green-Ampt infiltration.
#' @param lnTe Log of saturated soil transmissivity, ln(m^2/h).
#' @param td Unsaturated zone delay per metre of deficit (h/m).
#' @param dt Time step length (hours).
#' @param k0 Surface infiltration capacity (m/h). Default `Inf`, meaning
#'   no infiltration excess.
#' @param h Time-area histogram for channel routing. Default `1`, meaning
#'   no routing.
#' @param keep_hru If `TRUE`, also keep every HRU's states at every time
#'   step. Get them with [hru_states()]. Off by default to save memory.
#' @param infiltration How infiltration is calculated: `"constant"` (a
#'   fixed capacity `k0`) or `"green_ampt"`.
#' @param psi Wetting front suction (m) (`"green_ampt"`).
#' @param dtheta Moisture deficit across the wetting front (`"green_ampt"`).
#' @param ga_reset Hours without rain after which a new infiltration event
#'   starts. Default `6`; original TOPMODEL effectively uses `1`.
#' @param n_sub Sub-steps per time step for the Green-Ampt calculation.
#' @param profile Transmissivity profile: how lateral flow falls as the soil
#'   dries. `"exponential"` (the default, classic TOPMODEL), `"power"`
#'   (T0 (1 - D/Dmax)^n, deep tropical soils), `"bounded"` (exponential
#'   reaching zero at `Dmax`: shallow soils, peat, streams that stop flowing)
#'   or `"double"` (a fast layer with decay `m` over a slow layer with `m2`).
#' @param n Power-law exponent (`profile = "power"`).
#' @param Dmax Maximum deficit (m), where lateral flow stops (`"power"`,
#'   `"bounded"`). One value, or one per HRU.
#' @param m2 Decay parameter of the slow layer (m) (`"double"`).
#' @param share Share of transmissivity in the fast layer, 0-1 (`"double"`).
#' @param n_sub_lat Implicit sub-steps for lateral flow with the `"power"`
#'   and `"double"` profiles.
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
#' @section Transmissivity profiles:
#' `profile` sets how lateral subsurface flow falls as an HRU's saturated
#' zone dries (deficit D):
#'
#' | `profile` | T / T0 | Extra parameters | Suits |
#' |---|---|---|---|
#' | `"exponential"` | exp(-D/m) | none | Temperate soils; classic TOPMODEL |
#' | `"bounded"` | (exp(-D/m) - exp(-Dmax/m)) / (1 - exp(-Dmax/m)) | `Dmax` | Shallow soils over rock, peat |
#' | `"power"` | (1 - D/Dmax)^n | `Dmax`, `n` | Deep weathered soils; `n = 1` is linear |
#' | `"double"` | share exp(-D/m) + (1 - share) exp(-D/m2) | `m2`, `share` | A fast shallow layer over a slow deep store |
#'
#' Only `"bounded"` and `"power"` let flow stop altogether (at `Dmax`), as
#' in streams that dry up; with `"exponential"` and `"double"` it only
#' declines. `"bounded"` approaches zero gradually, `"power"` with small `n`
#' more sharply. Each setting can be one value or one per HRU, for example
#' from [lc_values()].
#'
#' The exponential and bounded profiles are solved exactly each step; power
#' and double use implicit sub-steps (`n_sub_lat`). A saturated HRU drains
#' at its saturated rate, T0 tan(beta) / L, and any further water becomes
#' return flow.
#'
#' Green-Ampt infiltration currently assumes conductivity falls
#' exponentially with `m`, whatever the profile.
#'
#' @references
#' Ambroise, B., Beven, K. and Freer, J. (1996). Toward a generalization of
#' the TOPMODEL concepts: topographic indices of hydrological similarity.
#' Water Resources Research, 32(7), 2135-2145.
#'
#' Beven, K. and Freer, J. (2001). A dynamic TOPMODEL. Hydrological
#' Processes, 15(10), 1993-2011.
#'
#' Iorgulescu, I. and Musy, A. (1997). Generalization of TOPMODEL for a
#' power law transmissivity profile. Hydrological Processes, 11(9),
#' 1353-1355.
#' @export
run_dynamic <- function(rain, ETp, unit_tab, W_units, W_river,
                        S0, Sr0, SrMax, m, lnTe, td, dt, k0 = Inf, h = 1,
                        keep_hru = FALSE, infiltration = c("constant", "green_ampt"),
                        psi = 0.1, dtheta = 0.3, ga_reset = 6, n_sub = 20,
                        profile = c("exponential", "power", "bounded", "double"),
                        n = 2, Dmax = NULL, m2 = NULL, share = 0.5, n_sub_lat = 20) {

  infiltration <- match.arg(infiltration)
  profile      <- match.arg(profile)
  if (profile %in% c("power", "bounded") && is.null(Dmax))
    stop("profile = '", profile, "' needs `Dmax`")
  if (profile == "double" && is.null(m2))
    stop("profile = 'double' needs `m2`")

  n_steps  <- length(rain)
  n_u      <- nrow(unit_tab)
  area     <- unit_tab$area
  river_ar <- max(0, 1 - sum(area))

  # Parameters: a value for either all HRUs or one per HRU
  SrMax  <- rep(SrMax, length.out = n_u)
  m      <- rep(m, length.out = n_u)
  lnTe   <- rep(lnTe, length.out = n_u)
  td     <- rep(td, length.out = n_u)
  k0     <- rep(k0, length.out = n_u)
  psi    <- rep(psi, length.out = n_u)
  dtheta <- rep(dtheta, length.out = n_u)
  n      <- rep(n, length.out = n_u)
  share  <- rep(share, length.out = n_u)
  if (!is.null(Dmax)) Dmax <- rep(Dmax, length.out = n_u)
  if (!is.null(m2))   m2   <- rep(m2,   length.out = n_u)

  # Working values: one per unit
  S       <- rep(S0, length.out = n_u)   # saturated zone deficit
  if (profile %in% c("power", "bounded")) S <- pmin(S, Dmax)  # can't start deeper than the soil
  Srz     <- pmin(rep(Sr0, length.out = n_u), SrMax)          # root zone deficit
  Suz     <- rep(0, n_u)                 # unsaturated zone storage
  surf_in <- rep(0, n_u)                 # surface water arriving from upslope
  F_inf   <- rep(0, n_u)                 # Green-Ampt cumulative infiltration
  dry     <- rep(0, n_u)                 # hours since water last arrived

  # One per time step
  qb  <- numeric(n_steps)   # subsurface flow reaching the river
  qof <- numeric(n_steps)   # overland flow: infiltration excess + saturation excess + return flow
  ea  <- numeric(n_steps)
  s   <- numeric(n_steps)   # area-weighted saturated deficit
  srz <- numeric(n_steps)
  suz <- numeric(n_steps)
  sur <- numeric(n_steps)

  if (keep_hru) {
    S_hru   <- matrix(NA_real_, n_steps, n_u)
    Srz_hru <- matrix(NA_real_, n_steps, n_u)
    Suz_hru <- matrix(NA_real_, n_steps, n_u)
  }

  ord <- unit_order(W_units)

  # Inputs for the C++ lateral flow loop
  ord0      <- as.integer(ord) - 1L                  # C++ counts from 0
  W_mat     <- as.matrix(W_units)                    # plain numeric matrix for C++
  prof_code <- match(profile, c("exponential", "power", "bounded", "double")) - 1L
  Dmax_c    <- if (is.null(Dmax)) rep(Inf, n_u) else Dmax   # unused unless needed
  m2_c      <- if (is.null(m2))   rep(1, n_u)   else m2

  for (t in 1:n_steps) {
    # Infiltration
    water <- rain[t] + surf_in
    if (infiltration == "constant") {
      ie <- infil_excess(rain = water, k0 = k0, dt = dt)
    } else {
      ga    <- ga_step(F_inf, water, k0, psi, dtheta, m, dt, n_sub)
      ie    <- list(infil = ga$infil, fex = ga$fex)
      dry   <- ifelse(water > 0, 0, dry + dt)
      F_inf <- ifelse(dry >= ga_reset, 0, ga$F)
    }

    rz <- root_zone(Srz = Srz, infil = ie$infil, ETp = ETp[t], SrMax = SrMax)
    uz <- unsat_zone(Suz = Suz, drain = rz$drain, S = S, td = td, dt = dt)

    # Lateral flow: all units, top of the hillslope down (in C++, src/lateral.cpp)
    lat  <- lateral_cpp(S, uz$quz, ord0, unit_tab$tanb, unit_tab$L, lnTe, m, n,
                        Dmax_c, m2_c, share, W_mat, area, dt, prof_code,
                        as.integer(n_sub_lat))
    S    <- lat$S
    qout <- lat$qout

    # Surface water: infiltration excess, saturation excess and return flow
    q_river <- sum(qout * area * W_river)
    rf      <- pmax(0, -S)
    surf    <- ie$fex + uz$excess + rf
    ex_s    <- exchange(qout = surf, area = area, W_units = W_units, W_river = W_river)
    surf_in <- ex_s$qin
    sur[t]  <- sum(surf_in * area)
    S       <- pmax(0, S)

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
