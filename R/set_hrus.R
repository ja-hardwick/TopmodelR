#' Change a parameter for chosen HRUs
#'
#' Sets `value` for the HRUs that meet a condition written with the columns of `unit_tab`
#' (e.g. `landcover_name =="pasture" and band == 1`), leaving the other HRUs unchanged. May be useful for land cover change scenarios such as planting trees on some HRUs.
#'
#' @param x Current values, one per HRU (e.g. from [lc_values()]), or a single value for all HRUs
#' @param unit_tab The HRU table from [build_hrus()]
#' @param where A condition using `unit_tab` columns
#' @param value The new value for the chosen HRUs
#' @return The values, one per HRU, with the chosen HRUs changed
#'
#' @examples
#' unit_tab <- data.frame(unit = 1:4, band = c(1, 1, 2, 2),
#'                        landcover_name = c("bog", "pasture", "pasture", "bog"))
#' Kc <- lc_values(transform(unit_tab, landcover = c(1, 2, 2, 1)), bog = 1, pasture = 1)
#' set_hrus(Kc, unit_tab, where = landcover_name == "pasture" & band == 1, value = 3)
#'
#'@export
set_hrus <-function(x, unit_tab, where, value){
  rows <- eval(substitute(where), unit_tab, parent.frame())
  if(!is.logical(rows) || length(rows) != nrow(unit_tab))
    stop("`where` must be a condition on unit_tab columns, e.g. landcover == 3 & band == 1")
  rows[is.na(rows)] <- FALSE

  if(length(x) == 1) x <- rep(x, nrow(unit_tab))
  if(length(x) != nrow(unit_tab))
    stop("x needs one value per HRU, or a single value")

  x[rows] <- value
  x
}
