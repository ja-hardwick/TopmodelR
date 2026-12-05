#' Plot GLUE uncertainty bounds
#'
#' Draws the band between two quantiles from [glue_bounds()] or
#' [glue_run()], with the median and, optionally, observed flow.
#'
#' @param bounds Matrix of quantiles, one row per time step, as returned by
#'   [glue_bounds()] (or the `bounds` element of [glue_run()]).
#' @param obs Optional observed flow, one value per time step.
#' @param time Optional times for the x-axis (for example date-times).
#'   Defaults to 1, 2, 3, ...
#' @param lower,upper Names of the columns that make the band.
#' @param cumecs If `TRUE`, converts flow to m^3/s (needs`area`)
#' @param area Catchment area (km^2), used when cumecs = `TRUE`
#' @param dt Length of time step (h), used when cumecs = `TRUE`
#' @return A ggplot object, so more layers can be added.
#' @importFrom ggplot2 .data
#' @examples
#' # Ten synthetic runs of one storm: the same shape, scaled up or down a little
#' set.seed(1)
#' hours <- 1:48
#' storm <- 0.0005 + 0.002 * exp(-(hours - 12)^2 / 20)   # flow, m per hour
#' runs  <- sapply(runif(10, 0.8, 1.2), function(k) storm * k)
#' score <- runif(10, 0.7, 0.9)                          # e.g. NSE of each run
#'
#' b <- glue_bounds(runs, score, threshold = 0.7)
#'
#' # Flow as depth per time step
#' plot_glue(b, obs = storm * 1.1)
#'
#' # The same, in m^3/s for a 10 km^2 catchment
#' plot_glue(b, obs = storm * 1.1, cumecs = TRUE, area = 10)
#'
#' # It returns a ggplot, so layers can be added
#' plot_glue(b, obs = storm * 1.1) +
#' ggplot2::ggtitle("GLUE 5-95% band")+
#' ggplot2::theme_bw()
#' @export
plot_glue <- function(bounds, obs = NULL, time = NULL,
                      cumecs = FALSE, area = NULL, dt = 1,
                      lower = "5%", upper = "95%") {
  if (is.null(time)) time <- seq_len(nrow(bounds))

  if (cumecs) {
    if (is.null(area)) stop("give the catchment area (km^2) to plot in cumecss")
    bounds <- to_cumecs(bounds, area, dt)
    if (!is.null(obs)) obs <- to_cumecs(obs, area, dt)
  }

  ylab <- if (cumecs) expression(Flow ~ (m^3 ~ s^-1)) else "Flow (m per time step)"

  df <- data.frame(time  = time,
                   lower = bounds[, lower],
                   upper = bounds[, upper])

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$time)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
                         fill = "lightblue") +
    ggplot2::labs(x = NULL, y = "Flow")

  if ("50%" %in% colnames(bounds)) {
    df$median <- bounds[, "50%"]
    p <- p + ggplot2::geom_line(data = df, ggplot2::aes(y = .data$median),
                                colour = "blue")
  }

  if (!is.null(obs)) {
    df$obs <- obs
    p <- p + ggplot2::geom_line(data = df, ggplot2::aes(y = .data$obs),
                                colour = "grey20", linetype = "dashed")
  }

  p
}
