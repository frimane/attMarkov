# Scoring simulated ensembles and building the score tables.

# losses of an ensemble matrix from simulate() / peen_simulate(); see score_paths in solar.cpp
score_sim <- function(sim, S, Y) score_paths(sim$X, S, Y, sim$V)

# smart persistence: kc stays at its last value (no ensemble, so no PIT, coverage or width)
persistence_loss <- function(kc0, Y) {
  na <- matrix(NA_real_, nrow(Y), ncol(Y))
  err <- abs(kc0 - Y)
  list(crps = err, ae = err, se = err^2, e = kc0 - Y, pit = na, coverage80 = na, coverage95 = na,
       width80 = na, width95 = na)
}

# distance of the PIT histogram to uniform (%) and mean PIT (ideal 0.5)
pit_stats <- function(p, B) {
  p <- p[!is.na(p)]
  if (!length(p)) return(c(NA_real_, NA_real_))
  f <- tabulate(findInterval(p, seq_len(B - 1) / B) + 1L, B) / length(p)
  c(100 * 0.5 * sum(abs(f - 1 / B)), mean(p))
}

# Scores per model x group (all origins, then each regime) x reported horizon. Skill is against
# persistence and against PeEn; errors are normalised by the mean observed kc.
score_table <- function(loss, Y, regime, cfg) {
  hz <- cfg$report_horizons
  groups <- c(list(all = seq_len(nrow(Y))), stats::setNames(lapply(seq_len(cfg$n_regimes), function(g) which(regime == g)),
                                                            seq_len(cfg$n_regimes)))
  raw <- function(l, j) {
    cm <- function(M) colMeans(M[j, hz, drop = FALSE])
    list(crps = cm(l$crps), rmse = sqrt(cm(l$se)), mae = cm(l$ae), mbe = cm(l$e), ymean = cm(Y))
  }
  rows <- list()
  for (g in names(groups)) {
    j <- groups[[g]]
    if (!length(j)) next
    base <- raw(loss$Persistence, j)
    pe <- raw(loss$PeEn, j)
    for (nm in names(loss)) {
      l <- loss[[nm]]; r <- raw(l, j)
      ps <- vapply(hz, function(h) pit_stats(l$pit[j, h], cfg$pit_bins), numeric(2))
      cm <- function(M) colMeans(M[j, hz, drop = FALSE])
      rows[[length(rows) + 1]] <- data.frame(
        regime = g, model = nm, horizon = hz, n = length(j),
        crps = r$crps, rmse = r$rmse, mae = r$mae, mbe = r$mbe, ymean = r$ymean,
        ncrps_pct = 100 * r$crps / r$ymean, nrmse_pct = 100 * r$rmse / r$ymean,
        nmae_pct = 100 * r$mae / r$ymean, nmbe_pct = 100 * r$mbe / r$ymean,
        crps_skill_pct = 100 * (1 - r$crps / base$crps), rmse_skill_pct = 100 * (1 - r$rmse / base$rmse),
        mae_skill_pct = 100 * (1 - r$mae / base$mae), crps_skill_vs_peen_pct = 100 * (1 - r$crps / pe$crps),
        coverage80_pct = 100 * cm(l$coverage80), coverage95_pct = 100 * cm(l$coverage95),
        width80 = cm(l$width80), width95 = cm(l$width95), pit_dev_pct = ps[1, ], pit_mean = ps[2, ],
        row.names = NULL)
    }
  }
  do.call(rbind, rows)
}

# PIT histogram counts (all origins) of every ensemble model
pit_table <- function(loss, cfg) {
  B <- cfg$pit_bins
  rows <- list()
  for (nm in setdiff(names(loss), "Persistence")) for (h in cfg$report_horizons) {
    p <- loss[[nm]]$pit[, h]
    rows[[length(rows) + 1]] <- data.frame(
      model = nm, horizon = h, n = length(p),
      t(stats::setNames(tabulate(findInterval(p, seq_len(B - 1) / B) + 1L, B), paste0("bin", seq_len(B)))),
      row.names = NULL)
  }
  do.call(rbind, rows)
}
