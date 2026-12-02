enforce_order <- function(W_units, W_river, band, class) {
  ord  <- order(-band, class)                 # far bands first; drier classes first
  rank <- integer(length(ord))
  rank[ord] <- seq_along(ord)                 # each unit's position in that order

  back <- outer(rank, rank, ">=")             # TRUE where unit j isn't after unit i
  W_units[back] <- 0                          # remove backward (and self) shares

  tot <- rowSums(W_units) + W_river
  W_river[tot == 0] <- 1                      # a unit left with nowhere to go drains to the river
  tot[tot == 0] <- 1
  list(W_units = W_units / tot, W_river = W_river / tot)
}
