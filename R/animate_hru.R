#' Animate HRU values over time
#'
#' Draws one map per row of `values` and joins them into an animated GIF,
#' for example to show the saturated area growing and shrinking during a
#' storm. All frames share one colour scale, so colours are comparable.
#' Needs the gifski package.
#'
#' @inheritParams hru_raster
#' @param file Path of the GIF to write.
#' @param fill Label for the colour scale.
#' @param delay Seconds between frames.
#' @param width,height Size of the GIF in pixels.
#' @param palette A ColorBrewer palette name, e.g. `"Blues"`, `"YlGnBu"`, `"RdBu"`.
#' @param direction `-1` (the default) gives the darkest colour to the
#'   lowest values, so for deficits wet areas are dark blue. Use `1` for
#'   stores where high values are wet, such as `Suz`.
#' @inheritParams map_hru
#' @return The path of the GIF, invisibly.
#'
#' @export
animate_hru <- function(unit, unit_tab, values, file = "hru.gif", names = NULL,
                        fill = "Value", palette = "Blues", direction = -1,axes = c("data", "degrees"), delay = 0.2, width = 600, height = 600) {
  if (!requireNamespace("gifski", quietly = TRUE))
    stop("animate_hru() needs the gifski package: install.packages(\"gifski\")")
  axes <- match.arg(axes)

  r    <- hru_raster(unit, unit_tab, values, names)
  lims <- range(terra::values(r), na.rm = TRUE)       # one scale for every frame

  gifski::save_gif({
    for (k in seq_len(terra::nlyr(r))) {
      p <- ggplot2::ggplot() +
        tidyterra::geom_spatraster(data = r[[k]]) +
        ggplot2::scale_fill_distiller(palette = palette, direction = direction,
                                      limits = lims, na.value = NA) +
        ggplot2::labs(fill = fill, title = names(r)[k])
      p <- suppressMessages(p + ggplot2::coord_sf(datum = sf::st_crs(terra::crs(r))))
      print(p)
    }
  }, gif_file = file, width = width, height = height, delay = delay)

  invisible(file)
}
