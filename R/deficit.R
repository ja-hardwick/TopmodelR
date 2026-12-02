#' Mean topographic index
#'
#' Area weighted mean of the topographic index across all classes, lambda.
#'
#' @param topidx Data frame with columns 'index' and 'area'
#' @return A single numeric value: the mean topographic index, ln(m)
#' @export
mean_index <- function(topidx) {
  sum(topidx$index * topidx$area)
}

#' Local saturation deficit
#'
#'Calculates the saturation deficity for each class from the catchment mean and its topographic index: Sbar + m * (lambda - index).
#'Classes wetter than average get a smaller deficit: zero or below mean saturated.
#'
#' @param Sbar Mean saturation deficit (m)
#' @param m decay parameter for soil transmisitivity with deficit (m)
#' @param lambda Area weighted mean topographic index, from [mean_index()]
#' @param index Topographic index of each class, ln(m)
#' @return Local saturation deficit one per class (m)
#' @export
local_deficit <- function(Sbar, m, lambda, index){
  Sbar + m * (lambda - index)
}



