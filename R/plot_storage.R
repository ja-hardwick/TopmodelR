#' Plot catchment water stores over time
#'
#' Draws the area-weighted saturated zone deficit, root zone deficit and
#' unsaturated zone storage from [run_dynamic()], one panel each, with
#' rainfall on top if given. Values are shown in mm.
#'
#' @param out Output of [run_dynamic()].
#' @param time Optional times for the x-axis. Defaults to 1, 2, 3, ...
#' @param rain Optional rainfall (m per time step), drawn as a top panel.
#'
#' @return A ggplot object.
#'
#' @importFrom ggplot2 .data
#' @export
plot_storage <- function(out, time = NULL, rain = NULL) {
  if (is.null(time)) time <- seq_len(nrow(out))

  stores <- c(s   = "Saturated zone deficit",
              srz = "Root zone deficit",
              suz = "Unsaturated zone storage")
  panels <- if (is.null(rain)) stores else c("Rainfall", stores)

  long <- data.frame(
    time  = rep(time, length(stores)),
    panel = rep(stores, each = nrow(out)),
    value = unlist(out[names(stores)], use.names = FALSE) * 1000   # m -> mm
  )
  if (!is.null(rain))
    long <- rbind(data.frame(time = time, panel = "Rainfall", value = rain * 1000), long)
  long$panel <- factor(long$panel, levels = panels)

  ggplot2::ggplot(long, ggplot2::aes(x = .data$time, y = .data$value)) +
    ggplot2::geom_line() +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "mm")
}
