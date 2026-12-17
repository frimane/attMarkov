# Simulating future paths. Every model gets the same uniforms for the same path and step
# (common random numbers): the streams of step h depend on (seed, h) only.

# u picks the next bin, u2 the within-bin change, v randomises the PIT. They are drawn in this
# order from one stream per step.
draw_streams <- function(seed, N, O, H, mult = 7919L, two = TRUE) {
  U1 <- U2 <- matrix(0, N, H)
  V <- matrix(0, O, H)
  for (h in seq_len(H)) {
    set.seed(seed + mult * h)
    U1[, h] <- stats::runif(N)
    if (two) U2[, h] <- stats::runif(N)
    V[, h] <- stats::runif(O)
  }
  list(U1 = U1, U2 = U2, V = V)
}

# S paths per origin from a Markov or kernel candidate: (origins * S) x H matrix of kc
simulate <- function(mod, bins, org, S, seed) {
  O <- nrow(org$W); H <- ncol(org$Y)
  st <- draw_streams(seed, O * S, O, H)
  list(X = sim_paths(mod, bins, org$W, org$kc0, S, st$U1, st$U2), V = st$V)
}

# persistence changes over 1..H minutes in the training years, with the month and regime of the
# origin (computed once per station)
peen_changes <- function(df, cfg) {
  n <- nrow(df)
  tr <- which(df$split == "train" & !is.na(df$regime))
  lapply(seq_len(cfg$horizon), function(h) {
    ok <- tr[tr + h <= n]
    ok <- ok[df$seg[ok + h] == df$seg[ok]]
    list(d = df$kc[ok + h] - df$kc[ok], month = df$month[ok], regime = df$regime[ok])
  })
}

# Persistence ensemble pools: changes of the origin's regime in the training month; with fewer than
# peen_min of them, that regime in all training months; with fewer than 10, all regimes of the month.
peen_pools <- function(ch, cfg, month) {
  lapply(seq_len(cfg$n_regimes), function(g) lapply(ch, function(x) {
    p <- x$d[x$month == month & x$regime == g]
    if (length(p) < cfg$peen_min) p <- x$d[x$regime == g]
    if (length(p) < 10) p <- x$d[x$month == month]
    p
  }))
}

# PeEn members: last observed kc plus a change drawn from the pool of the origin's regime
peen_simulate <- function(pools, bins, org, S, seed) {
  O <- nrow(org$W); H <- ncol(org$Y)
  st <- draw_streams(seed, O * S, O, H, mult = 104729L, two = FALSE)
  rg <- org$regime; rg[is.na(rg)] <- 1L
  of <- rep(seq_len(O), each = S)
  X <- matrix(0, O * S, H)
  for (h in seq_len(H)) for (g in unique(rg)) {
    sel <- which(rg[of] == g)
    pool <- pools[[g]][[h]]
    X[sel, h] <- org$kc0[of[sel]] + pool[pmin(floor(st$U1[sel, h] * length(pool)) + 1L, length(pool))]
  }
  list(X = pmin(pmax(X, bins$bounds[1, "lo"]), bins$bounds[nrow(bins$bounds), "hi"]), V = st$V)
}
