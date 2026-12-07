#' Plot potential against actual evapotranspiration
#'
#' Compares the evapotranspiration the air could take up (`ETp`, an input)
#' with what the model actually evaporates (`ea`), which is less when the
#' root zone is drying out. Shown as daily totals (`type = "daily"`, needs
#' `time`) or running totals (`type = "cumulative"`).
#'
#' @param out Output of [run_dynamic()].
#' @param ETp The potential evapotranspiration used for the run (m per time step).
#' @param time Times of each step (date-times). Needed for `type = "daily"`.
#' @param type `"daily"` or `"cumulative"`.
#' @param unit_tab Optional HRU table from [build_hrus()]. If given, `ETp` is
#'   scaled by the HRUs' share of the catchment (river cells do not
#'   evaporate in the model), so the two lines are directly comparable.
#'
#' @return A ggplot object.
#'
#' @importFrom ggplot2 .data
#' @export
plot_et <- function(out, ETp, time = NULL, type = c("daily", "cumulative"),
                    unit_tab = NULL) {
  type <- match.arg(type)
  if (length(ETp) != nrow(out)) stop("ETp must have one value per time step of out")
  share <- if (is.null(unit_tab)) 1 else sum(unit_tab$area)
  pot   <- ETp * share
  act   <- out$ea
  lev   <- c("Potential", "Actual")

  if (type == "daily") {
    if (is.null(time)) stop("type = \"daily\" needs time")
    day  <- as.Date(time)
    pot_d <- tapply(pot, day, sum)
    act_d <- tapply(act, day, sum)
    x     <- as.Date(names(pot_d))
    long <- data.frame(time  = rep(x, 2),
                       what  = factor(rep(lev, each = length(x)), levels = lev),
                       value = c(pot_d, act_d) * 1000)
    ylab <- "mm per day"
  } else {
    x <- if (is.null(time)) seq_along(pot) else time
    long <- data.frame(time  = rep(x, 2),
                       what  = factor(rep(lev, each = length(x)), levels = lev),
                       value = c(cumsum(pot), cumsum(act)) * 1000)
    ylab <- "Cumulative (mm)"
  }

  ggplot2::ggplot(long, ggplot2::aes(x = .data$time, y = .data$value, colour = .data$what)) +
    ggplot2::geom_line() +
    ggplot2::scale_colour_manual(values = c(Potential = "darkorange", Actual = "darkseagreen4")) +
    ggplot2::labs(x = NULL, y = ylab, colour = NULL)
}
