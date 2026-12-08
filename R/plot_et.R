#' Plot potential against actual evapotranspiration
#'
#' Compares the evapotranspiration the air could take up (`ETp`, an input)
#' with what the model actually evaporates (`ea`), which is less when the
#' root zone is drying out. Shown as daily totals (`type = "daily"`, needs
#' `time`) or running totals (`type = "cumulative"`).
#'
#' With canopy interception, actual evaporation is split into transpiration
#' (`ea`) and interception loss (`ec`). Their total can exceed `ETp` when
#' `Kc > 1` or a wet-canopy `Eo` is used, because a wet canopy evaporates
#' faster than the grass reference crop.
#'
#' @param out Output of [run_dynamic()].
#' @param ETp The potential evapotranspiration used for the run (m per time step).
#' @param time Times of each step (date-times). Needed for `type = "daily"`.
#' @param type `"daily"` or `"cumulative"`.
#' @param unit_tab Optional HRU table from [build_hrus()]. If given, `ETp` is
#'   scaled by the HRUs' share of the catchment (river cells do not
#'   evaporate in the model), so the lines are directly comparable.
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
  ec    <- if (is.null(out$ec)) rep(0, nrow(out)) else out$ec   # older outputs: no canopy

  series <- if (any(ec > 0)) {
    list(Potential = pot, Transpiration = out$ea, Interception = ec,
         `Total actual` = out$ea + ec)
  } else {
    list(Potential = pot, Actual = out$ea)
  }
  lev <- names(series)

  if (type == "daily") {
    if (is.null(time)) stop("type = \"daily\" needs time")
    day   <- as.Date(time)
    daily <- lapply(series, function(v) tapply(v, day, sum))
    x     <- as.Date(names(daily[[1]]))
    vals  <- unlist(daily)
    ylab  <- "mm per day"
  } else {
    x    <- if (is.null(time)) seq_along(pot) else time
    vals <- unlist(lapply(series, cumsum))
    ylab <- "Cumulative (mm)"
  }

  long <- data.frame(time  = rep(x, length(lev)),
                     what  = factor(rep(lev, each = length(x)), levels = lev),
                     value = unname(vals) * 1000)

  ggplot2::ggplot(long, ggplot2::aes(x = .data$time, y = .data$value, colour = .data$what)) +
    ggplot2::geom_line() +
    ggplot2::scale_colour_manual(values = c(Potential = "darkorange", Actual = "darkseagreen4",
                                            Transpiration = "darkseagreen4",
                                            Interception = "steelblue",
                                            `Total actual` = "black")) +
    ggplot2::labs(x = NULL, y = ylab, colour = NULL)
}
