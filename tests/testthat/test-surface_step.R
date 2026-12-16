chain <- function(nu, Ltot = 1000) {
  W <- matrix(0, nu, nu)
  if (nu > 1) for (i in 1:(nu - 1)) W[i, i + 1] <- 1
  list(W = W, Wr = c(rep(0, nu - 1), 1), area = rep(1 / nu, nu), L = rep(Ltot / nu, nu))
}

test_that("water is conserved", {
  set.seed(1); n <- 6
  W <- matrix(0, n, n)
  for (i in 1:(n - 1)) { j <- (i + 1):n; W[i, j] <- runif(length(j)) }
  Wr <- runif(n); Wr[n] <- 1
  tot <- rowSums(W) + Wr; W <- W / tot; Wr <- Wr / tot
  area <- runif(n); Sl <- runif(n, 0, 0.01); St <- runif(n, 0, 0.01)
  I <- runif(n, 0, 0.01); L <- runif(n, 50, 500)
  r <- surface_step(Sl, St, I, 1:n, W, Wr, area, L, vsf = 200, dt = 1)
  expect_equal(sum((Sl + St + I) * area), sum((r$Sl + r$St) * area) + r$q_river)
})

test_that("a store with no inflow empties exponentially", {
  r <- surface_step(0, 0.01, 0, 1, matrix(0, 1, 1), 1, 1, L = 100, vsf = 50, dt = 1)
  expect_equal(r$St, 0.01 * exp(-0.5))
})

test_that("vsf = Inf sends everything to the river in the same step", {
  ch <- chain(5)
  r  <- surface_step(rep(0.002, 5), rep(0.001, 5), rep(0.003, 5), 1:5,
                     ch$W, ch$Wr, ch$area, ch$L, vsf = Inf, dt = 1)
  expect_equal(r$q_river, 0.006)
  expect_equal(c(r$Sl, r$St), rep(0, 10))
})

test_that("mean travel time doesn't depend on the number of HRUs", {
  mean_time <- function(nu, vsf = 100, dt = 0.1, steps = 2000) {
    ch <- chain(nu); Sl <- rep(1, nu); St <- rep(0, nu); q <- numeric(steps)
    for (t in 1:steps) {
      r  <- surface_step(Sl, St, rep(0, nu), 1:nu, ch$W, ch$Wr, ch$area, ch$L, vsf, dt)
      Sl <- r$Sl; St <- r$St; q[t] <- r$q_river
    }
    sum(((1:steps) - 0.5) * dt * q) / sum(q)
  }
  expect_equal(mean_time(1),  5, tolerance = 1e-3)    # 1000 m / (2 x 100 m/h)
  expect_equal(mean_time(10), 5, tolerance = 1e-3)
})

test_that("steady storage matches a kinematic plane, whatever the HRUs", {
  steady <- function(nu) {
    ch <- chain(nu); Sl <- St <- rep(0, nu)
    for (t in 1:3000) {
      r <- surface_step(Sl, St, rep(0.001, nu), 1:nu, ch$W, ch$Wr, ch$area, ch$L, 100, 0.1)
      Sl <- r$Sl; St <- r$St
    }
    sum((Sl + St) * ch$area)
  }
  expect_equal(steady(1),  0.05, tolerance = 1e-6)     # r L / (2 v), r = 0.01 m/h
  expect_equal(steady(10), 0.05, tolerance = 1e-6)
})

test_that("the C++ version matches the R version", {
  set.seed(3); n <- 50
  W <- matrix(0, n, n)
  for (i in 1:(n - 1)) {
    j <- sample((i + 1):n, min(3, n - i))
    W[i, j] <- runif(length(j))
  }
  Wr <- runif(n) * rbinom(n, 1, 0.3); Wr[n] <- 1
  tot <- rowSums(W) + Wr; W <- W / tot; Wr <- Wr / tot
  area <- runif(n); Sl <- runif(n, 0, 0.01); St <- runif(n, 0, 0.01)
  I <- runif(n, 0, 0.01); L <- runif(n, 50, 500)
  v <- runif(n, 50, 500); v[5] <- Inf                 # include one instant HRU

  r  <- surface_step(Sl, St, I, 1:n, W, Wr, area, L, v, dt = 1)
  cc <- surface_cpp(Sl, St, I, 0:(n - 1), W, Wr, area, L, v, dt = 1)
  expect_equal(cc$Sl, r$Sl)
  expect_equal(cc$St, r$St)
  expect_equal(cc$qout, r$qout)
  expect_equal(cc$q_river, r$q_river)
})
