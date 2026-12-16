# Shared by the run_dynamic tests: a tiny hillslope of three HRUs in a chain,
# the last draining to the river, with a 100 mm storm
mini_hill <- function() {
  W <- matrix(0, 3, 3, dimnames = list(1:3, 1:3))
  W[1, 2] <- 1
  W[2, 3] <- 1
  list(unit_tab = data.frame(unit = 1:3, area = c(0.3, 0.3, 0.3),
                             tanb = c(0.2, 0.15, 0.1), L = c(200, 200, 200)),
       W_units  = W,
       W_river  = stats::setNames(c(0, 0, 1), 1:3),
       rain     = c(rep(0, 5), rep(0.01, 10), rep(0, 33)),   # m per hour
       ETp      = rep(1e-4, 48))
}

mini_args <- function(h) {
  list(rain = h$rain, ETp = h$ETp, unit_tab = h$unit_tab,
       W_units = h$W_units, W_river = h$W_river,
       S0 = 0.005, Sr0 = 0, SrMax = 0.02, m = 0.01, lnTe = 1, td = 1, dt = 1)
}
