#' Run the dynamic, spatially distributed TOPMODEL
#'
#' Simulates catchment streamflow with the catchment split into
#' hydrological response units (HRUs). Each HRU has its own canopy (if
#' interception is on), root zone, unsaturated zone and saturated zone.
#' Water flows between HRUs downslope, both underground (solved exactly for
#' the exponential and bounded profiles, numerically for the others) and
#' over the surface, where it can soak back in. After Beven and Freer (2001).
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
#'   See the "Transmissivity profiles" section.
#' @param n Power-law exponent (`profile = "power"`).
#' @param Dmax Maximum deficit (m), where lateral flow stops (`"power"`,
#'   `"bounded"`). One value, or one per HRU.
#' @param m2 Decay parameter of the slow layer (m) (`"double"`).
#' @param share Share of transmissivity in the fast layer, 0-1 (`"double"`).
#' @param n_sub_lat Implicit sub-steps for lateral flow with the `"power"`
#'   and `"double"` profiles.
#' @param interception Canopy interception: `"none"` (the default),
#'   `"fraction"` (a fixed share `int_frac` of rain is lost, as in
#'   SD-TOPMODEL) or `"store"` (the sparse Rutter model; see [canopy_step()]).
#'   See the "Canopy interception" section.
#' @param int_frac Share of rain intercepted (`"fraction"`), 0-1.
#' @param cover Canopy cover fraction, 0-1 (`"store"`).
#' @param Scmax Canopy storage capacity per unit ground area (m): S in
#'   Eliades et al. (2022) (`"store"`).
#' @param Cc0 Canopy storage at the start, per unit canopy area (m).
#' @param Kc Wet-canopy evaporation as a multiple of `ETp`, used when `Eo`
#'   is not given.
#' @param Eo Wet-canopy evaporation (m per time step): one value per step,
#'   or a matrix with one row per step and one column per HRU. If `NULL`,
#'   `Kc * ETp` is used.
#' @param evaporation Canopy evaporation equation: `"constant"` (eq. 13 of
#'   Eliades et al.) or `"wetness"` (eq. 10).
#' @param rain Rain reaching the catchment (m per step): a vector (the same
#'   for every HRU) or a matrix with one row per step and one column per HRU,
#'   in `unit_tab` order (for example `snow_model()$liquid_hru`).
#' @param rain_river Rain on the river cells (m per step), one value per step.
#'   Default: `rain` (vector), or the area-weighted mean of the HRUs' rain
#'   (matrix). With snow, use `snow_model()$liquid_river`.
#' @param surface How surface water moves between HRUs: `"hop"` (one HRU
#'   downslope per time step, the original scheme; its speed depends on HRU
#'   size), `"instant"` (straight to the river in the same step; for
#'   diagnosis), or `"store"` (surface stores emptying at speed `vsf`, so
#'   travel times don't depend on HRU size).
#' @param vsf Surface flow speed (m per hour) for `surface = "store"`; one
#'   value or one per HRU. Typical overland flow is 0.01-0.5 m/s
#'   (36-1800 m/h). `Inf` behaves like `"instant"`.
#'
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
#' @section Canopy interception:
#' With `interception = "store"`, each HRU has a canopy store following the
#' sparse Rutter model as set out by Eliades et al. (2022): rain on gaps
#' (share 1 - `cover`) falls through; rain on the canopy fills a store of
#' capacity `Scmax / cover`, overflows, and evaporates at up to `Eo`. The
#' share of evaporative demand used on wet leaves is taken off the ETp
#' passed to the root zone. With `"fraction"`, a fixed share of rain is
#' removed and the root zone gets the full ETp. Surface water flowing in
#' from upslope, and rain falling on river cells, are not intercepted.
#' Canopy settings can be one value or one per HRU.
#'
#' @references
#' Ambroise, B., Beven, K. and Freer, J. (1996). Toward a generalization of
#' the TOPMODEL concepts: topographic indices of hydrological similarity.
#' Water Resources Research, 32(7), 2135-2145.
#'
#' Beven, K. and Freer, J. (2001). A dynamic TOPMODEL. Hydrological
#' Processes, 15(10), 1993-2011.
#'
#' Eliades, M., Bruggeman, A., Djuma, H., Christou, A., Rovanias, K. and
#' Lubczynski, M. W. (2022). Testing three rainfall interception models and
#' different parameterization methods with data from an open Mediterranean
#' pine forest. Agricultural and Forest Meteorology, 313, 108755.
#'
#' Iorgulescu, I. and Musy, A. (1997). Generalization of TOPMODEL for a
#' power law transmissivity profile. Hydrological Processes, 11(9),
#' 1353-1355.
#'
#' @return A data frame with one row per time step, all area-weighted
#'   over the catchment:
#'   \describe{
#'     \item{qb}{Subsurface flow reaching the river (m per time step).}
#'     \item{qof}{Surface flow reaching the river, plus rain falling directly
#'       on river cells when HRUs do not cover the whole catchment
#'       (m per time step).}
#'     \item{qtot}{Total flow reaching the river, `qb + qof`.}
#'     \item{ea}{Actual evapotranspiration from the root zone (m per time step).}
#'     \item{ec}{Interception loss (m per time step).}
#'     \item{s}{Saturated zone deficit, end of step (m).}
#'     \item{srz}{Root zone deficit, end of step (m).}
#'     \item{suz}{Unsaturated zone storage, end of step (m).}
#'     \item{sur}{Surface water in transit between HRUs, end of step (m).}
#'     \item{sc}{Canopy storage per unit ground area, end of step (m).}
#'     \item{q}{Flow at the outlet, after channel routing (m per time step).}
#'   }
#' @export
run_dynamic <- function(rain, ETp, unit_tab, W_units, W_river,
                        S0, Sr0, SrMax, m, lnTe, td, dt, k0 = Inf, h = 1,
                        keep_hru = FALSE, infiltration = c("constant", "green_ampt"),
                        psi = 0.1, dtheta = 0.3, ga_reset = 6, n_sub = 20,
                        profile = c("exponential", "power", "bounded", "double"),
                        n = 2, Dmax = NULL, m2 = NULL, share = 0.5, n_sub_lat = 20,
                        interception = c("none", "fraction", "store"),
                        int_frac = 0, cover = 1, Scmax = NULL, Cc0 = 0,
                        Kc = 1, Eo = NULL, evaporation = c("constant", "wetness"),
                        surface = c("hop", "instant", "store"), vsf = NULL,
                        rain_river = NULL) {

  infiltration <- match.arg(infiltration)
  profile      <- match.arg(profile)
  interception <- match.arg(interception)
  evaporation  <- match.arg(evaporation)
  surface      <- match.arg(surface)

  n_steps  <- NROW(rain)
  n_u      <- nrow(unit_tab)
  area     <- unit_tab$area
  river_ar <- max(0, 1 - sum(area))

  # Rain: one series for all HRUs (vector) or one column per HRU (matrix)
  rain_mat <- is.matrix(rain)
  if (rain_mat && ncol(rain) != n_u)
    stop("`rain` as a matrix needs one column per HRU (", n_u, "), in unit_tab order")
  if (is.null(rain_river))
    rain_river <- if (rain_mat) as.vector(rain %*% area) / sum(area) else rain
  if (length(rain_river) != n_steps)
    stop("`rain_river` needs one value per time step")

  if (profile %in% c("power", "bounded") && is.null(Dmax))
    stop("profile = '", profile, "' needs `Dmax`")
  if (profile == "double" && is.null(m2))
    stop("profile = 'double' needs `m2`")
  if (interception == "store" && is.null(Scmax))
    stop("interception = 'store' needs `Scmax`")
  if (surface == "store" && is.null(vsf))
    stop("surface = 'store' needs `vsf` (surface flow speed, m per hour)")
  if (!is.null(Eo) && NROW(Eo) != n_steps)
    stop("`Eo` needs one value per time step (or one row per step, one column per HRU)")
  if (infiltration == "green_ampt" && profile != "exponential")
    warning("Green-Ampt infiltration assumes conductivity falls exponentially with `m`, ",
            "whatever `profile` is", call. = FALSE)

  # Parameters: a value for either all HRUs or one per HRU
  SrMax    <- rep(SrMax, length.out = n_u)
  m        <- rep(m, length.out = n_u)
  lnTe     <- rep(lnTe, length.out = n_u)
  td       <- rep(td, length.out = n_u)
  k0       <- rep(k0, length.out = n_u)
  psi      <- rep(psi, length.out = n_u)
  dtheta   <- rep(dtheta, length.out = n_u)
  n        <- rep(n, length.out = n_u)
  share    <- rep(share, length.out = n_u)
  cover    <- rep(cover, length.out = n_u)
  int_frac <- rep(int_frac, length.out = n_u)
  Kc       <- rep(Kc, length.out = n_u)
  if (!is.null(Dmax))  Dmax  <- rep(Dmax,  length.out = n_u)
  if (!is.null(m2))    m2    <- rep(m2,    length.out = n_u)
  if (!is.null(Scmax)) Scmax <- rep(Scmax, length.out = n_u)

  # Working values: one per unit
  S       <- rep(S0, length.out = n_u)   # saturated zone deficit
  if (profile %in% c("power", "bounded")) S <- pmin(S, Dmax)  # can't start deeper than the soil
  Srz     <- pmin(rep(Sr0, length.out = n_u), SrMax)          # root zone deficit
  Suz     <- rep(0, n_u)                 # unsaturated zone storage
  Cc      <- rep(Cc0, length.out = n_u)  # canopy storage, per unit canopy area
  surf_in <- rep(0, n_u)                 # surface water offered to infiltration
  Sl      <- rep(0, n_u)                 # surface store: water made in the HRU
  St      <- rep(0, n_u)                 # surface store: water from upslope
  F_inf   <- rep(0, n_u)                 # Green-Ampt cumulative infiltration
  dry     <- rep(0, n_u)                 # hours since water last arrived

  # One per time step
  qb  <- numeric(n_steps)   # subsurface flow reaching the river
  qof <- numeric(n_steps)   # overland flow: infiltration excess + saturation excess + return flow
  ea  <- numeric(n_steps)
  ec  <- numeric(n_steps)   # interception loss
  s   <- numeric(n_steps)   # area-weighted saturated deficit
  srz <- numeric(n_steps)
  suz <- numeric(n_steps)
  sur <- numeric(n_steps)   # surface water in transit
  sc  <- numeric(n_steps)   # canopy storage, per unit ground area

  if (keep_hru) {
    S_hru   <- matrix(NA_real_, n_steps, n_u)
    Srz_hru <- matrix(NA_real_, n_steps, n_u)
    Suz_hru <- matrix(NA_real_, n_steps, n_u)
    Sc_hru  <- matrix(NA_real_, n_steps, n_u)
  }

  ord <- unit_order(W_units)

  # Inputs for the C++ loops
  ord0      <- as.integer(ord) - 1L                  # C++ counts from 0
  W_mat     <- as.matrix(W_units)                    # plain numeric matrix for C++
  prof_code <- match(profile, c("exponential", "power", "bounded", "double")) - 1L
  Dmax_c    <- if (is.null(Dmax)) rep(Inf, n_u) else Dmax   # unused unless needed
  m2_c      <- if (is.null(m2))   rep(1, n_u)   else m2
  if (surface == "store") {
    vsf <- rep(vsf, length.out = n_u)
    if (any(vsf <= 0)) stop("`vsf` must be positive (use Inf for instant)")
  }

  for (t in 1:n_steps) {
    P_t <- if (rain_mat) rain[t, ] else rain[t]      # rain on each HRU this step

    # Canopy: rain -> throughfall, and ETp left for transpiration
    if (interception == "store") {
      Eo_t  <- if (is.null(Eo)) Kc * ETp[t] else if (is.matrix(Eo)) Eo[t, ] else Eo[t]
      cs    <- canopy_step(Cc, P_t, Eo_t, ETp[t], cover, Scmax, evaporation)
      Cc    <- cs$Cc
      P_g   <- cs$TF
      ETp_t <- cs$ETp_left
      ec_t  <- cs$I
    } else if (interception == "fraction") {
      P_g   <- P_t * (1 - int_frac)
      ETp_t <- ETp[t]
      ec_t  <- P_t * int_frac
    } else {
      P_g   <- P_t
      ETp_t <- ETp[t]
      ec_t  <- 0
    }

    # Infiltration (surface water from upslope isn't intercepted)
    water <- P_g + surf_in
    if (infiltration == "constant") {
      ie <- infil_excess(rain = water, k0 = k0, dt = dt)
    } else {
      ga    <- ga_step(F_inf, water, k0, psi, dtheta, m, dt, n_sub)
      ie    <- list(infil = ga$infil, fex = ga$fex)
      dry   <- ifelse(water > 0, 0, dry + dt)
      F_inf <- ifelse(dry >= ga_reset, 0, ga$F)
    }

    rz <- root_zone(Srz = Srz, infil = ie$infil, ETp = ETp_t, SrMax = SrMax)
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

    if (surface == "store") {
      # Stored water was offered to infiltration this step (as surf_in); what
      # came back up to that amount is still stored water, the rest is new
      held    <- Sl + St
      back    <- pmin(ie$fex + uz$excess, held)
      f       <- ifelse(held > 0, back / held, 0)
      ss      <- surface_cpp(Sl * f, St * f, surf - back, ord0, W_mat, W_river,
                             area, unit_tab$L, vsf, dt)     # src/surface.cpp
      Sl      <- ss$Sl
      St      <- ss$St
      ex_s    <- list(q_river = ss$q_river)
      surf_in <- Sl + St                                    # offered to infiltration next step
      sur[t]  <- sum(surf_in * area)
    } else if (surface == "instant") {
      # All surface water reaches the river in this step
      ex_s    <- list(q_river = sum(surf * area))
      surf_in <- rep(0, n_u)
      sur[t]  <- 0
    } else {
      # One HRU downslope per step (the original scheme)
      ex_s    <- exchange(qout = surf, area = area, W_units = W_units, W_river = W_river)
      surf_in <- ex_s$qin
      sur[t]  <- sum(surf_in * area)
    }

    S   <- pmax(0, S)
    Srz <- rz$Srz
    Suz <- uz$Suz

    qb[t]  <- q_river
    qof[t] <- ex_s$q_river + rain_river[t] * river_ar   # rain on river cells isn't intercepted
    ea[t]  <- sum(rz$Ea * area)
    ec[t]  <- sum(ec_t * area)
    s[t]   <- sum(S * area)
    srz[t] <- sum(Srz * area)
    suz[t] <- sum(Suz * area)
    sc[t]  <- sum(cover * Cc * area)

    if (keep_hru) {
      S_hru[t, ]   <- S
      Srz_hru[t, ] <- Srz
      Suz_hru[t, ] <- Suz
      Sc_hru[t, ]  <- cover * Cc
    }
  }
  q <- route_flow(gen = qb + qof, h = h)

  out <- data.frame(qb = qb, qof = qof, qtot = qb + qof,
                    ea = ea, ec = ec, s = s, srz = srz, suz = suz,
                    sur = sur, sc = sc, q = q)

  if (keep_hru) attr(out, "hru") <- list(S = S_hru, Srz = Srz_hru, Suz = Suz_hru, Sc = Sc_hru)
  out
}
