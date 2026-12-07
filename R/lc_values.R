#' Give each HRU a value according to its grouping
#'
#' Turns values given per group, either by name or number, into one value per HRU, ready to pass as a parameter in model running functions.
#'
#' @param unit_tab The HRU table from [build_hrus()]
#' @param ... Named values, one per group by name (e.g. `bog = 0.0005`), which needs `landcover_name_name` in [build_hrus()] or by number. Every group in `unit_tab` needs a value.
#' @param by The column of `unit_tab` that defines each group (default: `"landcover"`)
#' @return One value per HRU, in the order of `unit_tab`
#'
#' @examples
#' unit_tab <- data.frame(unit = 1:4, landcover = c(1, 2, 2, 3),
#'                        landcover_name = c("bog", "moorland", "moorland", "pasture"))
#' lc_values(unit_tab, bog = 0.0005, moorland = 0.001, pasture = 0.002)
#' lc_values(unit_tab, `1` = 0.0005, `2` = 0.001, `3` = 0.002)    # by number
#'
#'@export
lc_values <- function(unit_tab, ..., by = "landcover"){
  vals <- c(...)
  if(is.null(names(vals)) || any(names(vals) == ""))
    stop("give each value a name, e.g. bog = 0.0005")

  key <- unit_tab[[by]]
  if(is.null(key)) stop("unit_tab has no column '", by, "'")
  if(!all(grepl("^[0-9]+$", names(vals)))){
    name_col <- paste0(by, "_name")
    key <- unit_tab[[name_col]]
    if(is.null(key))
      stop("unit tabe has no '", name_col, "' column: give landcover_names to build_hrus() or use numbers")
  }
  key <- as.character(key)

  unknown <- setdiff(names(vals), unique(key))
  if(length(unknown)) stop("not found in unit_tab ", paste(unknown, collapse = ", "))
  missing <- setdiff(unique(key), names(vals))
  if(length(missing)) stop("no value given for: ", paste(missing, collapse = ", "))
  unname(vals[key])
}













