#' Map HRU values over the catchment
#'
#' Draws one value per HRU as a map, or several maps side by side.
#'
#' @inheritParams hru_raster
#' @param fill Label for the colour scale.
#' @param palette A ColorBrewer palette name, e.g. `"Blues"`, `"YlGnBu"`, `"RdBu"`.
#' @param direction `-1` (the default) gives the darkest colour to the
#'   lowest values, so for deficits wet areas are dark blue. Use `1` for
#'   stores where high values are wet, such as `Suz`.
#' @return A ggplot object, so more layers or scales can be added.
#'
#' @export
map_hru <- function(unit, unit_tab, values, names = NULL, fill = "Value",
                    palette = "Blues", direction = -1) {
  r <- hru_raster(unit, unit_tab, values, names)

  p <- ggplot2::ggplot() +
    tidyterra::geom_spatraster(data = r) +
    ggplot2::scale_fill_distiller(palette = palette, direction = direction, na.value = NA) +
    ggplot2::labs(fill = fill)

  if (terra::nlyr(r) > 1) p <- p + ggplot2::facet_wrap(~lyr)
  p
}
