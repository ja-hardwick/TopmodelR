unit_order <- function(W_units) {
  n     <- nrow(W_units)
  done  <- rep(FALSE, n)
  order <- integer(0)
  while (!all(done)) {
    senders_done <- colSums(W_units[!done, , drop = FALSE] > 0) == 0
    ready <- which(!done & senders_done)
    if (length(ready) == 0) stop("W has a loop: units drain into each other in a circle")
    order <- c(order, ready)
    done[ready] <- TRUE
  }
  order
}
