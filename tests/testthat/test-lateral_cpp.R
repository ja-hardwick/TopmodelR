# A chain of three units: 1 drains to 2, 2 to 3, 3 to the river
net <- list(W = matrix(c(0, 1, 0,
                         0, 0, 1,
                         0, 0, 0), 3, 3, byrow = TRUE),
            area = c(0.2, 0.3, 0.5), tanb = c(0.2, 0.1, 0.05), L = c(50, 60, 80))
S   <- c(0.03, 0.02, 0.01)
quz <- c(0.001, 0.002, 0)

# The same step with the R functions, unit by unit
r_loop <- function(profile) {
  S <- S; qin <- rep(0, 3); qout <- rep(0, 3)
  for (i in 1:3) {
    r  <- quz[i] + qin[i]
    kw <- switch(profile,
                 exponential = lateral_kw(S[i], r, net$tanb[i], net$L[i], lnTe = 1, m = 0.02, dt = 1),
                 bounded     = lateral_bounded(S[i], r, net$tanb[i], net$L[i], lnTe = 1,
                                               m = 0.02, Dmax = 0.1, dt = 1),
                 lateral_step(S[i], r, net$tanb[i], net$L[i], lnTe = 1, dt = 1, n_sub = 20,
                              profile = profile, m = 0.02, n = 2, Dmax = 0.1, m2 = 0.1, share = 0.5))
    S[i] <- kw$S; qout[i] <- kw$qout
    qin  <- qin + qout[i] * net$area[i] * net$W[i, ] / net$area
  }
  list(S = S, qout = qout)
}

cpp_loop <- function(profile) {
  code <- match(profile, c("exponential", "power", "bounded", "double")) - 1L
  lateral_cpp(S, quz, 0:2, net$tanb, net$L, lnTe = rep(1, 3), m = rep(0.02, 3),
              n = rep(2, 3), Dmax = rep(0.1, 3), m2 = rep(0.1, 3), share = rep(0.5, 3),
              W = net$W, area = net$area, dt = 1, profile = code, n_sub = 20L)
}

for (p in c("exponential", "power", "bounded", "double")) {
  test_that(paste("C++ matches R:", p), {
    expect_equal(cpp_loop(p), r_loop(p), tolerance = 1e-8)
  })
}

test_that("lateral_cpp does not change the S passed in", {
  S_before <- S
  cpp_loop("power")
  expect_identical(S, S_before)
})
