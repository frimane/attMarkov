# Markov chains and the closed-form kernel. Every fitted candidate is a plain list of integer and
# numeric vectors (type, context length m, parameters, sparse counts), so it can be saved as is
# and handed to the C++ sampler. Counts are sparse: only contexts seen in training are stored.

last_cols <- function(W, m) W[, ncol(W) - m + seq_len(m), drop = FALSE]

# integer code of the last k bins of each window (oldest bin has weight 1); used for the Markov
# orders only, where K^k is far below 2^53 so the double is exact
ctx_code <- function(W, k, K) {
  if (K^k >= 2^53) stop("Markov context code would not be exact for K = ", K, ", order ", k, call. = FALSE)
  as.vector((last_cols(W, k) - 1) %*% K^(seq_len(k) - 1))
}

# counts of (row id, next bin) as CSR: ptr per row, next bin, count
sparse_counts <- function(id, y, nr, K) {
  cnt <- tabulate((id - 1L) * K + y, nr * K)
  nz <- which(cnt > 0L)
  list(ptr = c(0L, cumsum(tabulate((nz - 1L) %/% K + 1L, nr))), bin = (nz - 1L) %% K + 1L, cnt = cnt[nz])
}

# sparse transition table of order k: sorted context codes and their next-bin counts
markov_table <- function(W, y, k, K) {
  code <- ctx_code(W, k, K)
  ucode <- sort(unique(code))
  c(list(m = k, code = ucode), sparse_counts(match(code, ucode), y, length(ucode), K))
}

# One chain per order; the smoothing constant of each order is chosen on the validation month
# by the one-step closed-form bin CRPS. The order itself is chosen later by multi-step CRPS.
# With markov_backoff, a context of order k never seen in training uses order k-1, ..., 1.
fit_markov <- function(dat, cfg) {
  K <- dat$bins$K
  out <- list()
  for (k in cfg$markov_orders) {
    if (K^k * K > cfg$markov_max_cells) {
      log_msg(sprintf("    Markov order %d skipped: table would have %.1e cells (> markov_max_cells)", k, K^k * K))
      next
    }
    mod <- c(list(type = "markov", a = NA_real_), markov_table(dat$train$W, dat$train$y, k, K))
    if (isTRUE(cfg$markov_backoff) && k > 1L)
      mod$backoff <- lapply(rev(seq_len(k - 1L)), function(j) markov_table(dat$train$W, dat$train$y, j, K))
    sc <- markov_val(mod, last_cols(dat$val$W, k), dat$val$kc, dat$bins$atoms, cfg$markov_smooth)
    mod$a <- cfg$markov_smooth[which.min(sc)]
    log_msg(sprintf("    Markov order %d: smooth=%g val CRPS %.4f", k, mod$a, min(sc)))
    out[[paste0("Markov-", k)]] <- c(mod, list(val = min(sc), info = sprintf("order=%d smooth=%g", k, mod$a)))
  }
  out
}

# identical training contexts of the last m bins merged into one key with next-bin counts
# (grouping by exact equality, see ctx_group in solar.cpp)
merge_keys <- function(W, y, K, m) {
  ctx <- last_cols(W, m)
  g <- ctx_group(ctx, K)
  first <- !duplicated(g)
  c(list(keys = ctx[first, , drop = FALSE]), sparse_counts(g, y, sum(first), K))
}

# P(j) = (alpha * P_M(j | last bins) + sum_u w_u 1[next_u = j]) / (alpha + sum_u w_u),
# w_u = exp(-d(query, key_u) / (2 tau^2)). For every window length m, (tau, alpha) are tuned on the
# validation month by the one-step closed-form bin CRPS; the final m is chosen by multi-step CRPS.
# P_M is the prior chain (dat$bins$prior_mod, set in run_month): by default the Markov chain whose
# order and smoothing were selected on validation (Markov-best), read on its own last bins with backoff.
fit_kernel <- function(dat, cfg) {
  K <- dat$bins$K
  pm <- dat$bins$prior_mod
  if (is.null(pm)) stop("fit_kernel needs dat$bins$prior_mod (the prior chain)", call. = FALSE)
  out <- list()
  for (m in cfg$kernel_m) {
    mk <- merge_keys(dat$train$W, dat$train$y, K, m)
    qctx <- last_cols(dat$val$W, max(m, pm$m))            # kernel reads the last m bins, the prior its own
    g <- ctx_group(qctx, K)
    first <- !duplicated(g)
    t0 <- Sys.time()
    tot <- kernel_grid(qctx[first, , drop = FALSE], g, dat$val$kc,
                       mk$keys, mk$ptr, mk$bin, mk$cnt, pm, dat$bins$atoms,
                       cfg$kernel_tau, cfg$kernel_alpha)
    gi <- arrayInd(which.min(tot), dim(tot))      # first minimum, tau varying fastest
    tau <- cfg$kernel_tau[gi[1]]; alpha <- cfg$kernel_alpha[gi[2]]
    score <- min(tot) / length(dat$val$y)
    log_msg(sprintf("    Kernel m=%d: %d keys, %d validation windows, grid %d x %d in %.1fs; best tau=%g alpha=%g val CRPS %.4f",
                    m, nrow(mk$keys), length(dat$val$y), length(cfg$kernel_tau), length(cfg$kernel_alpha),
                    as.numeric(difftime(Sys.time(), t0, units = "secs")), tau, alpha, score))
    out[[paste0("Kernel-m", m)]] <- c(list(type = "kernel", m = m, tau = tau, alpha = alpha), mk,
                                      list(val = score, info = sprintf("m=%d tau=%g alpha=%g", m, tau, alpha)))
  }
  out
}
