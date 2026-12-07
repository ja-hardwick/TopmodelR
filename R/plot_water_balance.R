#' Plot the water balance of a dynamic model run
#'
#' Shows where the rain went: as totals over the run (`type = "total"`), or
#' as running totals through time (`type = "cumulative"`), where the gap
#' between rain and ET + flow is the water stored in the catchment. Both
#' are measured from the end of the first time step, as in [water_balance()].
#'
#' @param out Output of [run_dynamic()].
#' @param rain The rainfall used for the run (m per time step).
#' @param time Optional times for the x-axis (cumulative plot only).
#' @param type `"total"` or `"cumulative"`.
#'
#' @return A ggplot object.
#'
#' @importFrom ggplot2 .data
#' @export
plot_water_balance <- function(out, rain, time = NULL, type = c("total", "cumulative")) {
  type <- match.arg(type)

  if (type == "total") {
    b  <- water_balance(out, rain)[c("rain", "et", "flow", "storage")] * 1000   # mm
    df <- data.frame(part = factor(c("Rain", "ET", "Flow", "Storage change"),
                                   levels = c("Rain", "ET", "Flow", "Storage change")),
                     mm   = unname(b))
    ggplot2::ggplot(df, ggplot2::aes(x = .data$part, y = .data$mm)) +
      ggplot2::geom_col(fill = c("steelblue", "darkseagreen", "navy", "grey60")) +
      ggplot2::geom_text(ggplot2::aes(label = round(.data$mm)), vjust = -0.3) +
      ggplot2::labs(x = NULL, y = "mm")

  } else {
    n <- nrow(out)
    if (is.null(time)) time <- seq_len(n)
    k <- 2:n                                            # from the end of step 1
    rain_c <- cumsum(rain[k])
    flow_c <- cumsum(out$qtot[k])
    out_c  <- flow_c + cumsum(out$ea[k])                # ET + flow
    lev    <- c("Rain", "ET + flow", "Flow")
    long <- data.frame(time  = rep(time[k], 3),
                       what  = factor(rep(lev, each = length(k)), levels = lev),
                       value = c(rain_c, out_c, flow_c) * 1000)
    ggplot2::ggplot(long, ggplot2::aes(x = .data$time, y = .data$value, colour = .data$what)) +
      ggplot2::geom_line() +
      ggplot2::scale_colour_manual(values = c("steelblue", "darkseagreen4", "navy")) +
      ggplot2::labs(x = NULL, y = "Cumulative (mm)", colour = NULL)
  }
}
