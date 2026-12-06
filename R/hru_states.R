#' Get per-HRU states from a dynamic model run
#'
#' Extracts the states of every HRU at every time step from the output of
#' [run_dynamic()] run with `keep_hru = TRUE`.
#'
#' @param out Output of [run_dynamic()].
#'
#' @return A list of three matrices, each with one row per time step and
#'   one column per HRU (in the order of `unit_tab`):
#'   * `S`: saturated zone deficit (m); 0 means saturated.
#'   * `Srz`: root zone deficit (m).
#'   * `Suz`: unsaturated zone storage (m).
#'
#' @export
hru_states <- function(out) {
  h <- attr(out, "hru")
  if (is.null(h)) stop("no HRU states: run run_dynamic() with keep_hru = TRUE")
  h
}
