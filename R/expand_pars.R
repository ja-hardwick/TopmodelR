#' Expand a parameter set to one value per HRU
#'
#' Turns one row of parameters into a list for [run_dynamic()]. Parameters
#' named with a group ending, such as `m_1`, `m_2`, `m_3`, are matched to
#' it's corresponding HRU's group in `unit_tab[[by]]`, giving one value per HRU. Other
#' parameters are passed through as single values.
#' @param p A one-row data frame of parameters, e.g. a row from
#'   [sample_pars()].
#' @param unit_tab The HRU table from [build_hrus()].
#' @param by The column of `unit_tab` that defines the groups.
#' @return A named list with one element per parameter.
#' @examples
#' unit_tab <- data.frame(unit = 1:4, landcover = c(1, 2, 2, 1))
#' p <- data.frame(m_1 = 0.004, m_2 = 0.01, lnTe = 4)
#' expand_pars(p, unit_tab)
#'
#' @export
expand_pars <- function(p, unit_tab, by = "landcover") {
  nm      <- names(p)
  grouped <- grepl("_[0-9]+$", nm)
  out     <- as.list(p[1, !grouped, drop = FALSE])    # single parameters as they are

  for (base in unique(sub("_[0-9]+$", "", nm[grouped]))) {
    cols   <- nm[grouped & sub("_[0-9]+$", "", nm) == base]
    groups <- as.numeric(sub(".*_", "", cols))         # 1, 2, 3
    rows   <- match(unit_tab[[by]], groups)            # which column each HRU uses
    if (anyNA(rows)) stop("some HRUs have a ", by, " group with no ", base, " value")
    out[[base]] <- as.numeric(p[1, cols])[rows]
  }
  out
}
