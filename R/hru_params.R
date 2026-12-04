#' Paramaters for each HRU from a land cover/use table
#'
#' Looks up each Hydrological Response Unit (HRU) land cover/use group in a table of parameter values, returning one value per HRU for each parameter ready for [run_dynamic()].
#'
#' @param unit_tab The HRU table, from [build_hrus()] with a land use/cover map
#' @param lu_pars Data frame with `landuse` column, numbering mataching the land use/cover and one column per parameter value.
#' @return Named list: one vector per parameter per HRU
#' @export
hru_params <- function(unit_tab, lu_pars){
  rows <- match(unit_tab$landuse, lu_pars$landuse)
  if(anyNA(rows)) stop("some HRUs have a land-use/cover group not in the lu_pars")
  pars <- setdiff(names(lu_pars), "landuse")
  stats::setNames(lapply(pars, function(p) lu_pars[[p]][rows]), pars)
}
