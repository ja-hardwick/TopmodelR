#' Run the classic TOPMODEL
#'
#' Simulates catchment streamflow with classic, lumped TOPMODEL. The
#' catchment has one saturated zone, described by its mean saturation
#' deficit, while each topographic index class has its own root zone and
#' unsaturated zone. Overland flow comes from saturated classes and,
#' optionally, from infiltration excess; flow can be routed to the outlet
#' with a time-area histogram.
#'
#' @param rain Rainfall, one value per time step (m per time step).
#' @param topidx Data frame of topographic index classes with columns
#'   `index` and `area`, from [make_classes()].
#' @param qs0 Streamflow at the start (m/h), used to work out the starting
#'   mean saturation deficit with [init_sbar()].
#' @param lnTe Log of saturated soil transmissivity, ln(m^2/h).
#' @param dt Time step length (hours).
#' @param m Transmissivity decay parameter (m).
#' @param ETp Potential evapotranspiration, one value per time step
#'   (m per time step).
#' @param Sr0 Root zone deficit at the start, the same in every class (m).
#' @param SrMax Root zone capacity, its largest possible deficit (m).
#' @param td Unsaturated zone delay per metre of deficit (h/m).
#' @param h Time-area histogram: the fraction of flow arriving after 0, 1,
#'   2 ... time steps of delay, summing to 1. Default `1`, meaning no
#'   routing.
#' @param k0 Surface infiltration capacity (m/h). Default `Inf`, meaning no
#'   infiltration excess.
#' @return A data frame with one row per time step, all area-weighted over
#'   the catchment:
#'   \describe{
#'     \item{qb}{Baseflow (m per time step).}
#'     \item{qof}{Overland flow: saturation excess plus `fex` (m per time step).}
#'     \item{qtot}{Flow entering the channel, `qb + qof`, before routing
#'       (m per time step).}
#'     \item{sbar}{Mean saturation deficit, end of step (m).}
#'     \item{ea}{Actual evapotranspiration (m per time step).}
#'     \item{srz}{Root zone deficit, end of step (m).}
#'     \item{suz}{Unsaturated zone storage, end of step (m).}
#'     \item{q}{Flow at the outlet, after routing (m per time step).}
#'     \item{fex}{Infiltration excess part of `qof` (m per time step).}
#'   }
#' @export
run_topmodel <- function(rain, topidx, qs0, lnTe, dt, m, ETp, Sr0, SrMax, td, h = 1, k0 = Inf){

  n_steps <- length(rain)
  n_class <- nrow(topidx)

  Srz <- rep(Sr0, n_class)
  Suz <- rep(0, n_class)

  qb      <- numeric(n_steps)
  qof     <- numeric(n_steps)
  ea      <- numeric(n_steps)
  sbar    <- numeric(n_steps)
  srz     <- numeric(n_steps)
  suz     <- numeric(n_steps)
  fex     <- numeric(n_steps)

  lambda <- mean_index(topidx = topidx)
  Sbar <- init_sbar(qs0 = qs0, lnTe = lnTe, lambda = lambda, m = m)

  for (t in 1:n_steps) {
    S     <- local_deficit(Sbar = Sbar, m = m, lambda = lambda, index = topidx$index)
    ie <- infil_excess(rain = rain[t], k0 = k0, dt = dt)
    rz <- root_zone(Srz = Srz, infil = ie$infil, ETp = ETp[t], SrMax = SrMax)
    uz <- unsat_zone(Suz = Suz, drain = rz$drain, S = S, td = td, dt = dt)

    recharge <- sum(uz$quz * topidx$area)
    qb[t]  <- baseflow(Sbar = Sbar, m = m, lnTe = lnTe, lambda = lambda, dt = dt)
    Sbar   <- Sbar + qb[t] - recharge

    Srz <- rz$Srz
    Suz <- uz$Suz


    fex[t] <- ie$fex
    qof[t] <- sum(uz$excess * topidx$area) + ie$fex
    ea[t] <- sum(rz$Ea * topidx$area)
    sbar[t] <- Sbar
    srz[t] <- sum(Srz * topidx$area)
    suz[t] <- sum(Suz * topidx$area)
  }

  q <- route_flow(gen = qb + qof, h = h)

  data.frame(qb = qb,
             qof = qof,
             qtot = qb + qof,
             sbar = sbar,
             ea = ea,
             srz = srz,
             suz = suz,
             q = q,
             fex = fex)
}
