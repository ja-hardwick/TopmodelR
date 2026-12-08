# Made-up storms: 0.5-20 mm over 2-10 h, each followed by 24 dry hours
make_storms <- function(n = 60, seed = 1) {
  withr::local_seed(seed)
  P <- unlist(lapply(seq_len(n), function(i) {
    hrs <- sample(2:10, 1)
    c(rep(runif(1, 0.5, 20) / 1000 / hrs, hrs), rep(0, 24))
  }))
  P
}

throughfall <- function(P, S, c, ratio, Eo_dry = 0.0005) {
  Cc <- 0; TF <- numeric(length(P))
  for (t in seq_along(P)) {
    Eo <- if (P[t] > 0) ratio * P[t] else Eo_dry           # Gash ratio in rain, drying after
    cs <- canopy_step(Cc, P[t], Eo, ETp = 0, cover = c, S = S)
    Cc <- cs$Cc; TF[t] <- cs$TF
  }
  TF
}

test_that("fit_interception recovers known S, c and ratio", {
  P   <- make_storms()                                       # 60 storms
  TF  <- throughfall(P, S = 0.0015, c = 0.7, ratio = 0.1)
  fit <- fit_interception(P, TF)
  expect_equal(fit$c, 0.7, tolerance = 0.05)
  expect_equal(fit$S, 0.0015, tolerance = 0.25)
  expect_equal(fit$ratio, 0.1, tolerance = 0.3)
  expect_equal(nrow(fit$events), 60)
})

test_that("events with more throughfall than rain are dropped", {
  P  <- make_storms()                                        # 60 storms
  TF <- throughfall(P, S = 0.001, c = 0.6, ratio = 0.1)
  TF[which(P > 0)[1]] <- 1                                   # a gauge error in the first event
  fit <- fit_interception(P, TF)
  expect_true(fit$events$dropped[1])
  expect_equal(sum(fit$events$dropped), 1)
})
test_that("too few events gives a clear error", {
  expect_error(fit_interception(c(0.001, 0, 0), c(0.0005, 0, 0)), "not enough events")
})
