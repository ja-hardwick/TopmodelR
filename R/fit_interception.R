#' Fit canopy interception parameters from throughfall measurements
#'
#' Estimates canopy storage capacity `S`, canopy cover `c` and the Gash
#' ratio of wet-canopy evaporation to rainfall rate from paired rain and
#' throughfall records, by the regression method (Eliades et al., 2022,
#' section 2.5.2 and fig. 4, after Klaassen et al., 1998). Rain is split
#' into events separated by at least `event_gap` dry steps. Events too
#' small to saturate the canopy lie on TF = (1 - c) P; larger events lie
#' on TF = (1 - c E/R) P - S. The saturating rainfall `Ps` is chosen to give
#' the highest mean r-squared of the two lines.
#'
#' The results go straight into the canopy model: `S` as `Scmax` and `c` as
#' `cover` in [run_dynamic()], and `ratio` as `ratio` in [calculate_eo()].
#'
#' @param P Rainfall in the open, one value per time step (m).
#' @param TF Throughfall under the canopy, one value per time step (m).
#' @param event_gap Dry time steps that separate two events. Long enough
#'   for the canopy to dry; Eliades et al. tested 2, 6 and 12 hours.
#' @param Ps Candidate saturating rainfall amounts to try (m).
#' @param min_events Fewest events needed on each line.
#' @return A list:
#'   * `S`: canopy storage capacity per unit ground area (m).
#'   * `c`: canopy cover fraction.
#'   * `ratio`: mean wet-canopy evaporation over mean rainfall rate (E/R).
#'   * `Ps`: saturating rainfall chosen (m).
#'   * `r2`: r-squared of the two lines.
#'   * `events`: a data frame of event totals (`P`, `TF`, in m), whether
#'     each saturated the canopy, and whether it was dropped (TF > P).
#' @references
#' Eliades, M., Bruggeman, A., Djuma, H., Christou, A., Rovanias, K. and
#' Lubczynski, M. W. (2022). Testing three rainfall interception models and
#' different parameterization methods with data from an open Mediterranean
#' pine forest. Agricultural and Forest Meteorology, 313, 108755.
#' @export
fit_interception <- function(P, TF, event_gap = 6,
                             Ps = seq(0.0005, 0.004, by = 0.0001), min_events = 3) {
  if (length(P) != length(TF)) stop("P and TF need the same length")

  # Events: wet steps, joined unless separated by event_gap or more dry steps
  wet  <- P > 0
  runs <- rle(wet)
  dry_long <- !runs$values & runs$lengths >= event_gap
  id   <- cumsum(rep(dry_long, runs$lengths))           # new id after each long dry spell
  id[!wet] <- NA
  ev <- data.frame(P  = tapply(P[wet],  id[wet], sum),
                   TF = tapply(TF[wet], id[wet], sum))
  ev$dropped <- ev$TF > ev$P                             # wind or gauge error

  use <- ev[!ev$dropped, ]
  r2  <- function(x, y) if (length(x) > 2) stats::cor(x, y)^2 else NA

  # Try each Ps; keep the one with the best mean r-squared of the two lines
  fits <- lapply(Ps, function(ps) {
    small <- use$P < ps
    big   <- !small
    if (sum(small) < min_events || sum(big) < min_events) return(NULL)
    b1 <- sum(use$TF[small] * use$P[small]) / sum(use$P[small]^2)   # R1, through origin
    l2 <- stats::lm(TF ~ P, data = use[big, ])                        # R2
    list(Ps = ps, b1 = b1, a2 = unname(stats::coef(l2)[1]), b2 = unname(stats::coef(l2)[2]),
         r2 = c(R1 = r2(use$P[small], use$TF[small]), R2 = r2(use$P[big], use$TF[big])))
  })
  fits <- Filter(Negate(is.null), fits)
  if (length(fits) == 0) stop("not enough events either side of any Ps: try a wider Ps range")
  best <- fits[[which.max(sapply(fits, function(f) mean(f$r2)))]]

  c_fit <- 1 - best$b1
  S_fit <- -best$a2
  ratio <- (1 - best$b2) / c_fit
  if (c_fit <= 0 || c_fit > 1 || S_fit < 0 || ratio < 0)
    warning("fitted values are outside their physical range: check the data and event_gap",
            call. = FALSE)

  ev$saturated <- ev$P >= best$Ps
  list(S = S_fit, c = c_fit, ratio = ratio, Ps = best$Ps, r2 = best$r2, events = ev)
}
