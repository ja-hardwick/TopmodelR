#' Plot dot plot of score against each parameter value
#'
#' Plots every parameter set;s score against each parameter in turn, a panel per parameter. A clear peak shows a well constrained parameter value; a flat distribution indicates equifiniality.
#'
#' @param res Data frame of parameter sets and scores, e.g. from [score_pars()]
#' @param score Name of score column to plot e.g. NSE
#' @param pars Names of the parameter columns
#' @param threshold Optional behavioural threshold: parameter sets above it are coloured and a dashed line is drawn
#' @param log Names of parameters to plot on a log10 scale
#' @return A ggplot object
#'
#' @examples
#' pars <- sample_pars(200, a = c(0,2), b = c(0.01, 1), log = "b", seed = 1)
#' pars$nse <- 1 - (pars$a -1)^2
#' plot_dot_plot(pars, pars = c("a", "b"), threshold = 0.7, log = "b")
#' @importFrom ggplot2 .data
#' @export
plot_dot_plot <- function(res, score = 'nse', pars = NULL, threshold = NULL, log = character(0)){
  if (is.null(pars)) pars <- setdiff(names(res), score)
  res <- res[!is.na(res[[score]]), ]                   # drop failed runs

  labels <- ifelse(pars %in% log, paste0("log10(", pars, ")"), pars)
  values <- lapply(pars, function(p) if (p %in% log) log10(res[[p]]) else res[[p]])

  long <- data.frame(
    parameter = factor(rep(labels, each = nrow(res)), levels = labels),
    value     = unlist(values),
    score     = rep(res[[score]], times = length(pars))
  )
  long$behavioural <- if (is.null(threshold)) FALSE else long$score > threshold

  p <- ggplot2::ggplot(long, ggplot2::aes(x = .data$value, y = .data$score,
                                          colour = .data$behavioural)) +
    ggplot2::geom_point(size = 0.8) +
    ggplot2::facet_wrap(ggplot2::vars(.data$parameter), scales = "free_x") +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "grey60", `TRUE` = "blue"),
                                 guide = "none") +
    ggplot2::labs(x = NULL, y = toupper(score))

  if (!is.null(threshold))
    p <- p + ggplot2::geom_hline(yintercept = threshold, linetype = "dashed")
  p
}

