# Forecasting from a saved job result, without retraining.

# The trained model of (station, K, month): a plain list (bins, atoms, pools, tuned kernel, Markov
# tables, regimes, PeEn pools). out_dir defaults to output_dir of config.yml.
load_model <- function(station, K, month, out_dir = NULL) {
  if (is.null(out_dir)) out_dir <- yaml::read_yaml("config.yml")$output_dir
  f <- file.path(out_dir, "jobs", station, sprintf("K%d_m%02d.rds", K, month))
  if (!file.exists(f)) stop("No saved result: ", f, call. = FALSE)
  readRDS(f)$model
}

# Simulated future kc paths (n_paths x horizon) from the minutes in `history_kc` (consecutive daylight
# minutes without gaps, newest last: at least model$Lw values, and model$regimes needs lmax values for PeEn).
# name is "Kernel", "Markov-best", "Markov-<order>" or "PeEn". The same seed gives the same paths.
forecast_paths <- function(model, history_kc, n_paths, horizon, seed, name = "Kernel") {
  n <- length(history_kc)
  kc0 <- history_kc[n]
  if (name == "PeEn") {
    lmax <- model$spec$L
    if (n < lmax) stop("PeEn needs ", lmax, " history values to find the sky regime", call. = FALSE)
    if (horizon > length(model$peen[[1]])) stop("PeEn pools exist for horizons up to ", length(model$peen[[1]]), call. = FALSE)
    g <- regime_assign(history_kc, n, lmax, model$regimes$centre, model$regimes$spread, model$regimes$centres)
    st <- draw_streams(seed, n_paths, 1L, horizon, mult = 104729L, two = FALSE)
    X <- matrix(0, n_paths, horizon)
    for (h in seq_len(horizon)) {
      pool <- model$peen[[g]][[h]]
      X[, h] <- kc0 + pool[pmin(floor(st$U1[, h] * length(pool)) + 1L, length(pool))]
    }
    return(pmin(pmax(X, model$bounds[1, "lo"]), model$bounds[nrow(model$bounds), "hi"]))
  }
  mod <- switch(name, Kernel = model$kernel, `Markov-best` = model$markov[[model$markov_best]], model$markov[[name]])
  if (is.null(mod)) stop("Unknown model '", name, "'", call. = FALSE)
  if (n < model$Lw) stop("history_kc needs at least ", model$Lw, " values", call. = FALSE)
  # models saved before the prior became an option hold the first-order chain as a matrix (`prior`)
  if (is.null(model$prior_mod)) model$prior_mod <- model$markov[["Markov-1"]]
  W0 <- matrix(findInterval(history_kc[n - model$Lw + seq_len(model$Lw)], model$edges) + 1L, nrow = 1)
  st <- draw_streams(seed, n_paths, 1L, horizon)
  sim_paths(mod, model, W0, kc0, n_paths, st$U1, st$U2)
}
