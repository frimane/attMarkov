# Annual pooling and paired comparisons, computed on demand from the saved monthly scores
# (all_stations_scores.csv or a station's scores.csv). No Rcpp needed:
#   source("R/analysis.R"); s <- read_scores("results"); a <- aggregate_annual(s)

read_scores <- function(out_dir) {
  f <- file.path(out_dir, "all_stations_scores.csv")
  if (!file.exists(f)) stop("Not found: ", f, call. = FALSE)
  s <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
  s$regime <- as.character(s$regime)
  s
}

# Pool the monthly tests of each station and K. Months are weighted by their number of origins:
# RMSE through squared errors, the other measures through weighted means.
aggregate_annual <- function(scores) {
  d <- scores
  d$one <- 1
  d$w_crps <- d$n * d$crps; d$w_se <- d$n * d$rmse^2; d$w_mae <- d$n * d$mae; d$w_mbe <- d$n * d$mbe
  d$w_y <- d$n * d$ymean; d$w_c80 <- d$n * d$coverage80_pct; d$w_c95 <- d$n * d$coverage95_pct
  d$w_wd80 <- d$n * d$width80; d$w_wd95 <- d$n * d$width95
  keys <- c("station", "K", "regime", "model", "horizon")
  vals <- c("one", "n", "w_crps", "w_se", "w_mae", "w_mbe", "w_y", "w_c80", "w_c95", "w_wd80", "w_wd95")
  A <- stats::aggregate(d[vals], by = d[keys], FUN = sum)
  A$crps <- A$w_crps / A$n; A$rmse <- sqrt(A$w_se / A$n); A$mae <- A$w_mae / A$n; A$mbe <- A$w_mbe / A$n
  A$ymean <- A$w_y / A$n
  A$coverage80_pct <- A$w_c80 / A$n; A$coverage95_pct <- A$w_c95 / A$n
  A$width80 <- A$w_wd80 / A$n; A$width95 <- A$w_wd95 / A$n
  A$ncrps_pct <- 100 * A$crps / A$ymean; A$nrmse_pct <- 100 * A$rmse / A$ymean
  A$nmae_pct <- 100 * A$mae / A$ymean; A$nmbe_pct <- 100 * A$mbe / A$ymean

  pkeys <- setdiff(keys, "model")
  P <- A[A$model == "Persistence", c(pkeys, "crps", "rmse", "mae")]
  names(P)[names(P) %in% c("crps", "rmse", "mae")] <- c("p_crps", "p_rmse", "p_mae")
  A <- merge(A, P, by = pkeys, all.x = TRUE, sort = FALSE)
  A$crps_skill_pct <- 100 * (1 - A$crps / A$p_crps)
  A$rmse_skill_pct <- 100 * (1 - A$rmse / A$p_rmse)
  A$mae_skill_pct <- 100 * (1 - A$mae / A$p_mae)
  PE <- A[A$model == "PeEn", c(pkeys, "crps")]
  names(PE)[names(PE) == "crps"] <- "pe_crps"
  A <- merge(A, PE, by = pkeys, all.x = TRUE, sort = FALSE)
  A$crps_skill_vs_peen_pct <- 100 * (1 - A$crps / A$pe_crps)

  # in how many months does the model beat persistence (CRPS)?
  pm <- d[d$model == "Persistence", c("station", "K", "month", "regime", "horizon", "crps")]
  names(pm)[6] <- "crps_persistence"
  m2 <- merge(d[c("station", "K", "month", "regime", "model", "horizon", "crps")], pm,
              by = c("station", "K", "month", "regime", "horizon"), sort = FALSE)
  m2$better <- as.integer(m2$crps < m2$crps_persistence)
  A <- merge(A, stats::aggregate(m2["better"], by = m2[keys], FUN = sum), by = keys, all.x = TRUE, sort = FALSE)
  A$months_better_than_persistence <- ifelse(A$model == "Persistence", NA_integer_, A$better)
  names(A)[names(A) == "one"] <- "n_months"
  out <- A[c(keys, "n_months", "n", "crps", "rmse", "mae", "mbe", "ymean", "ncrps_pct", "nrmse_pct", "nmae_pct",
             "nmbe_pct", "crps_skill_pct", "rmse_skill_pct", "mae_skill_pct", "crps_skill_vs_peen_pct",
             "months_better_than_persistence", "coverage80_pct", "coverage95_pct", "width80", "width95")]
  out <- out[order(out$station, out$K, out$regime, out$horizon, out$model), ]
  rownames(out) <- NULL
  out
}

# Paired monthly comparison of model a with model b: one pair per month and a sign test on the number
# of months won (at most 12 pairs, so coarse, but distribution-free). a is better when the relative
# difference is negative.
compare_models <- function(scores, a, b) {
  keys <- c("station", "K", "month", "regime", "horizon")
  cols <- c(keys, "crps", "rmse", "mae")
  j <- merge(scores[scores$model == a, cols], scores[scores$model == b, cols], by = keys, suffixes = c("_a", "_b"))
  if (!nrow(j)) return(NULL)
  rows <- lapply(split(j, list(j$station, j$K, j$regime, j$horizon), drop = TRUE), function(g) {
    test <- function(x, y) {
      m <- nrow(g) - sum(x == y)
      if (m > 0) stats::binom.test(sum(x < y), m)$p.value else NA_real_
    }
    data.frame(model_a = a, model_b = b, station = g$station[1], K = g$K[1], regime = g$regime[1],
               horizon = g$horizon[1], n_months = nrow(g),
               mean_rel_crps_pct = 100 * mean(g$crps_a / g$crps_b - 1),
               months_a_better_crps = sum(g$crps_a < g$crps_b), sign_test_p_crps = test(g$crps_a, g$crps_b),
               mean_rel_rmse_pct = 100 * mean(g$rmse_a / g$rmse_b - 1),
               months_a_better_rmse = sum(g$rmse_a < g$rmse_b), sign_test_p_rmse = test(g$rmse_a, g$rmse_b),
               row.names = NULL)
  })
  do.call(rbind, rows)
}

compare_all <- function(scores) {
  pairs <- list(c("Kernel", "Markov-best"), c("Kernel", "PeEn"), c("Kernel", "Markov-1"), c("Kernel", "Kernel-noprior"))
  out <- do.call(rbind, lapply(pairs,
                               function(p) compare_models(scores, p[1], p[2])))
  if (is.null(out)) return(NULL)
  out <- out[order(out$model_a, out$model_b, out$station, out$K, out$regime, out$horizon), ]
  rownames(out) <- NULL
  out
}
