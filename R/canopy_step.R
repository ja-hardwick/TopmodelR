#' Canopy interception for one time step (sparse Rutter model)
#'
#' The revised ("sparse") Rutter model as set out by Eliades et al. (2022,
#' equations 8-13), after Rutter et al. (1971) and Valente et al. (1997).
#' Rain on the gaps between trees (share 1 - c) falls straight through.
#' Rain on the canopy fills a store; water above its capacity drains first
#' (eq. 9), then the wet canopy evaporates (eq. 13, or eq. 10). Stemflow is
#' not modelled separately: trunks are treated as part of the canopy.
#'
#' `S` is the storage capacity per unit **ground** area, as usually
#' reported; per unit **canopy** area it is `S / c`. `Cc` is per unit
#' canopy area.
#'
#' `ETp_left`, the evaporative demand left for transpiration, is not part
#' of the Rutter model: it is topmodelR's link to the root zone. It assumes
#' the share `c * Ec / Eo` of demand is used up on wet leaves; with
#' `Eo = Kc * ETp` this equals `ETp - c * Ec / Kc`.
#'
#' @param Cc Canopy storage at the start of the step, C_c(t-1), per unit
#'   canopy area (m).
#' @param P Rainfall during the step (m).
#' @param Eo Potential wet-canopy evaporation during the step (m), for
#'   example `Kc * ETp`, or Penman-Monteith with zero surface resistance.
#' @param ETp Potential evapotranspiration during the step (m).
#' @param cover Canopy cover fraction, c (0-1).
#' @param S Canopy storage capacity per unit ground area (m).
#' @param evaporation `"constant"` (eq. 13, the default, as used by
#'   Eliades et al.) or `"wetness"` (eq. 10, evaporation scaled by how
#'   full the store is).
#' @return A list, one value per unit:
#'   \describe{
#'     \item{Cc}{Canopy storage at the end of the step, C_c(t) (m).}
#'     \item{TF}{Throughfall, eq. 12 (m).}
#'     \item{I}{Interception loss per unit ground area, eq. 11 (m).}
#'     \item{ETp_left}{Evaporative demand left for transpiration (m).}
#'   }
#' @references
#' Eliades, M., Bruggeman, A., Djuma, H., Christou, A., Rovanias, K. and
#' Lubczynski, M. W. (2022). Testing three rainfall interception models and
#' different parameterization methods with data from an open Mediterranean
#' pine forest. Agricultural and Forest Meteorology, 313, 108755.
#'
#' Rutter, A. J., Kershaw, K. A., Robins, P. C. and Morton, A. J. (1971).
#' A predictive model of rainfall interception in forests, 1. Derivation of
#' the model from observations in a plantation of Corsican pine.
#' Agricultural Meteorology, 9, 367-384.
#'
#' Valente, F., David, J. S. and Gash, J. H. C. (1997). Modelling
#' interception loss for two sparse eucalypt and pine forests in central
#' Portugal using reformulated Rutter and Gash analytical models. Journal
#' of Hydrology, 190, 141-162.
#' @export
canopy_step <- function(Cc, P, Eo, ETp, cover, S,
                        evaporation = c("constant", "wetness")) {
  evaporation <- match.arg(evaporation)
  Sc <- ifelse(cover > 0, S / cover, 0)           # capacity per unit canopy area

  avail <- Cc + P                                 # C_c(t-1) + P(t)
  Dc    <- pmax(avail - Sc, 0)                    # eq. 9: drainage first
  wet   <- avail - Dc                             # water left on the canopy

  Ec <- if (evaporation == "constant") {
    pmin(Eo, wet)                                 # eq. 13
  } else {
    pmin(ifelse(Sc > 0, wet / Sc, 0) * Eo, wet)   # eq. 10
  }

  Cc <- wet - Ec                                  # eq. 8
  I  <- cover * Ec                                # eq. 11
  TF <- cover * Dc + (1 - cover) * P              # eq. 12

  ETp_left <- ETp * (1 - ifelse(Eo > 0, I / Eo, 0))   # topmodelR's link, not Rutter

  list(Cc = Cc, TF = TF, I = I, ETp_left = ETp_left)
}
