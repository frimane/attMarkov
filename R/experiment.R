# Monthly protocol. For every calendar month m and number of bins K: fit on month m of the training
# years, tune and select on month m of the validation year, score once on month m of the test year.
# Model selection uses the same quantity as the evaluation, the multi-step CRPS: (tau, alpha) and the
# smoothing are tuned by the cheap one-step bin CRPS inside each window length / order; the Markov order
# and the kernel window length are then chosen by multi-step validation CRPS / persistence CRPS,
# averaged over the reported horizons.

atomic_save_rds <- function(object, path) {
  tmp <- paste0(path, ".tmp-", Sys.getpid())
  saveRDS(object, tmp)
  if (file.exists(path)) unlink(path)
  file.rename(tmp, path)
}
atomic_write_csv <- function(x, path) {
  tmp <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(x, tmp, row.names = FALSE)
  if (file.exists(path)) unlink(path)
  file.rename(tmp, path)
}

# Version of the forecasting code: part of every job key, so results saved by an earlier version of
# the code are recomputed and never mixed with new ones.
pipeline_version <- "2026-12-prior-option"

# results of a job are only reused when the settings that affect them are unchanged
cfg_hash <- function(cfg) {
  f <- tempfile()
  dput(c(cfg[setdiff(names(cfg), c("workers", "resume", "stations", "months", "output_dir", "data_dir", "preset"))],
         list(pipeline_version = pipeline_version)), f)
  on.exit(unlink(f))
  unname(tools::md5sum(f))
}

# job key of a station: settings, code version and the station's input files (name, size, time),
# so regenerated data files are never matched with results computed from older ones
job_key <- function(cfg, station) {
  files <- station_files(cfg, station)
  info <- file.info(files)
  sig <- paste(basename(files), info$size, format(info$mtime, "%Y-%m-%d %H:%M:%OS3"), collapse = "|")
  f <- tempfile()
  writeLines(c(cfg_hash(cfg), sig), f)
  on.exit(unlink(f))
  unname(tools::md5sum(f))
}

job_path <- function(cfg, station, K, month) {
  file.path(cfg$output_dir, "jobs", station, sprintf("K%d_m%02d.rds", K, month))
}

# regimes, per-station tables and persistence changes shared by all jobs of a station
prepare_station <- function(cfg, station) {
  df <- load_station(cfg, station)
  fr <- fit_regimes(df, cfg)
  tab <- fr$reg$table
  log_msg("k-means regimes fitted on the training years: ",
          paste(sprintf("R%d mean_kc=%.2f sd_kc=%.3f share=%.0f%%", tab$regime, tab$mean_kc, tab$sd_kc,
                        100 * tab$share_of_training_windows), collapse = "; "))
  list(station = station, df = fr$df, reg = fr$reg, peen = peen_changes(fr$df, cfg),
       stages = attr(df, "stages"))
}

run_month <- function(st, cfg, K, month) {
  hz <- cfg$report_horizons
  dat <- build_month(st$df, cfg, K, month)
  test <- dat$test; vorg <- dat$vorg
  seed <- cfg$seed + 100L * month + K
  log_msg(sprintf("train windows=%d, validation windows=%d, validation origins=%d, test origins=%d",
                  length(dat$train$y), length(dat$val$y), length(vorg$row), length(test$row)))
  timing <- list()
  tick <- function(stage, model, t0, n_origins = NA_integer_, n_paths = NA_integer_)
    timing[[length(timing) + 1L]] <<- data.frame(stage = stage, model = model, n_origins = n_origins,
                                                 n_paths = n_paths,
                                                 seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))

  # Candidates and multi-step validation selection. The Markov orders are selected first; the prior of
  # the kernel is then the first-order chain (kernel_prior: 1, the model of the paper) or the selected
  # chain (kernel_prior: best, the variant of the paper), so that the kernel is tuned with the prior it
  # uses. With kernel_prior: best, the Kernel model with retrieval switched off is exactly Markov-best
  # of the same K.
  persistence_v <- colMeans(abs(vorg$kc0 - vorg$Y))     # persistence CRPS per horizon (= MAE)
  ms_ratio <- function(cands) vapply(names(cands), function(nm) {
    t0 <- Sys.time()
    sim <- simulate(cands[[nm]], bins, vorg, cfg$val_samples, seed)
    crps <- colMeans(score_sim(sim, cfg$val_samples, vorg$Y)$crps)
    log_msg(sprintf("validation sampling %s (%.1fs)", nm, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    mean(crps[hz] / persistence_v[hz])
  }, numeric(1))
  t0 <- Sys.time()
  cand_markov <- fit_markov(dat, cfg)
  tick("fit_and_tune", "Markov", t0)
  bins <- dat$bins
  t0 <- Sys.time()
  ratio_mk <- ms_ratio(cand_markov)
  best_mk <- names(cand_markov)[which.min(ratio_mk)]
  tick("multi_step_selection", "Markov", t0, length(vorg$row), cfg$val_samples)
  dat$bins$prior_mod <- if (identical(as.character(cfg$kernel_prior), "1")) cand_markov[["Markov-1"]] else cand_markov[[best_mk]]
  dat$bins$prior_name <- if (identical(as.character(cfg$kernel_prior), "1")) "Markov-1" else best_mk
  bins <- dat$bins
  log_msg(sprintf("kernel prior: %s (%s)", bins$prior_name, bins$prior_mod$info))
  t0 <- Sys.time()
  cand_kernel <- fit_kernel(dat, cfg)
  tick("fit_and_tune", "Kernel", t0)
  t0 <- Sys.time()
  ratio_k <- ms_ratio(cand_kernel)
  best_k <- names(cand_kernel)[which.min(ratio_k)]
  tick("multi_step_selection", "Kernel", t0, length(vorg$row), cfg$val_samples)
  cand <- c(cand_markov, cand_kernel)
  ratio <- c(ratio_mk, ratio_k)
  fits <- data.frame(candidate = names(cand), family = ifelse(grepl("^Kernel", names(cand)), "Kernel", "Markov"),
                     val_crps_bins = vapply(cand, `[[`, 1, "val"), val_ms_ratio = ratio,
                     settings = vapply(cand, `[[`, "", "info"), row.names = NULL)
  fits$settings[fits$family == "Kernel"] <- paste0(fits$settings[fits$family == "Kernel"], " prior=", bins$prior_name)
  fits$chosen <- ifelse(fits$candidate == best_mk, "Markov-best", ifelse(fits$candidate == best_k, "Kernel", ""))
  log_msg(sprintf("selected %s and %s (validation CRPS / persistence)", best_mk, best_k))

  # test forecasts: every Markov order, the selected kernel, PeEn and persistence
  S <- cfg$n_samples
  O <- length(test$row)
  fan <- unique(round(seq(1, O, length.out = min(cfg$fan_origins, O))))
  fan_rows <- as.vector(outer(seq_len(S), (fan - 1) * S, "+"))
  fan_paths <- function(X) round(aperm(array(X[fan_rows, , drop = FALSE], c(S, length(fan), ncol(X))), c(1, 3, 2)), 4)
  models <- c(cand[grep("^Markov-", names(cand))], list(Kernel = cand[[best_k]]))
  # Ablation: the selected kernel with the prior removed (alpha -> 0), i.e. retrieval alone. Where no
  # training history has a non-zero weight the prior is still used, since nothing else is available.
  if (isTRUE(cfg$ablation_no_prior)) {
    models[["Kernel-noprior"]] <- cand[[best_k]]
    models[["Kernel-noprior"]]$alpha <- 1e-12
  }
  loss <- list(); paths <- list()
  for (nm in names(models)) {
    log_msg(sprintf("test sampling %d paths x %d origins for %s", S, O, nm))
    t0 <- Sys.time()
    sim <- simulate(models[[nm]], bins, test, S, seed)
    tick("test_simulation", nm, t0, O, S)
    loss[[nm]] <- score_sim(sim, S, test$Y)
    if (nm != "Kernel-noprior") paths[[nm]] <- fan_paths(sim$X)
  }
  loss[["Markov-best"]] <- loss[[best_mk]]
  pools <- peen_pools(st$peen, cfg, month)
  t0 <- Sys.time()
  # PeEn does not use classes, so its draws must not depend on K: with this seed the PeEn of every
  # K job is identical (same origins, pools, bounds and uniforms), and every model is compared with
  # the same PeEn whatever K it was selected at.
  sim <- peen_simulate(pools, bins, test, S, cfg$seed + 100L * month)
  tick("test_simulation", "PeEn", t0, O, S)
  loss$PeEn <- score_sim(sim, S, test$Y)
  paths$PeEn <- fan_paths(sim$X)
  loss$Persistence <- persistence_loss(test$kc0, test$Y)

  regime <- test$regime; regime[is.na(regime)] <- 1L

  head <- data.frame(K = K, month = month)
  Y <- test$Y; colnames(Y) <- paste0("y", seq_len(ncol(Y)))
  list(
    scores = cbind(head, score_table(loss, test$Y, regime, cfg)),
    pit = cbind(head, pit_table(loss, cfg)),
    fits = cbind(head, fits),
    timing = cbind(head, do.call(rbind, timing)),
    status = data.frame(K = K, month = month, status = "ok", seconds = NA_real_, n_train = length(dat$train$y),
                        n_val = length(dat$val$y), n_origins = O),
    # everything needed to forecast: bins, pools, tuned models, regimes and PeEn pools
    model = c(bins, list(spec = list(station = st$station, K = K, L = cfg$lmax, Lw = bins$Lw, month = month,
                                     horizon = cfg$horizon),
                         markov = cand[grep("^Markov-", names(cand))], markov_best = best_mk,
                         kernel = cand[[best_k]], peen = pools, regimes = st$reg)),
    origins = cbind(data.frame(row = test$row, time = test$time, regime = test$regime, kc0 = test$kc0), Y),
    fans = list(origin = fan, paths = paths))
}

# errors raised by build_month when a station-month has too little data for the protocol
is_data_exclusion <- function(msg)
  grepl("^(Too few training rows|Insufficient windows|Duplicate level quantile edges|Empty level bin)", msg)
job_done <- function(status) grepl("^(ok|reused|skipped)", status)

# one (station, K, month) job: reuse the saved result or compute and save it atomically
run_job <- function(st, cfg, K, month, i, n_jobs, key) {
  f <- job_path(cfg, st$station, K, month)
  tag <- sprintf("JOB %d/%d | K%d m%02d", i, n_jobs, K, month)
  if (isTRUE(cfg$resume) && file.exists(f)) {
    r <- tryCatch(readRDS(f), error = function(e) NULL)
    if (!is.null(r) && identical(r$cfg_hash, key)) {
      r$status$status <- "reused"
      log_msg(tag, " | reused ", basename(f))
      return(r[intersect(c("scores", "pit", "fits", "timing", "status"), names(r))])
    }
    log_msg(tag, " | existing result is unreadable or from other settings; recomputing")
  }
  options(solar_tag = paste(st$station, tag))
  t0 <- Sys.time()
  res <- tryCatch(run_month(st, cfg, K, month), error = function(e) e)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(res, "error")) {
    msg <- conditionMessage(res)
    # a month without enough data is excluded by design (Section 2.1), not a failure
    excluded <- is_data_exclusion(msg)
    log_msg(if (excluded) "EXCLUDED (insufficient data): " else "FAILED: ", msg)
    return(list(status = data.frame(K = K, month = month, status = paste(if (excluded) "skipped:" else "error:", msg),
                                    seconds = secs, n_train = NA_integer_, n_val = NA_integer_, n_origins = NA_integer_)))
  }
  res$status$seconds <- secs
  res$cfg_hash <- key
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  atomic_save_rds(res, f)
  log_msg("done in ", fmt_secs(secs))
  res[c("scores", "pit", "fits", "timing", "status")]
}

# mclapply forks the process, so every worker shares the station data copy-on-write
run_parallel <- function(n, fun, workers) {
  if (workers > 1L && .Platform$OS.type == "unix")
    parallel::mclapply(seq_len(n), fun, mc.cores = min(workers, n), mc.preschedule = FALSE)
  else {
    if (workers > 1L) warning("parallel jobs need fork (Linux/macOS); running serially", call. = FALSE)
    lapply(seq_len(n), fun)
  }
}

run_station <- function(cfg, station) {
  options(solar_tag = station, solar_t0 = Sys.time())
  key <- job_key(cfg, station)
  sdir <- file.path(cfg$output_dir, "stations", station)
  dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
  marker <- file.path(sdir, "complete.txt")
  if (isTRUE(cfg$resume) && file.exists(marker) && identical(readLines(marker, 1), key)) {
    log_msg("all jobs finished in an earlier run; skipping")
    return("reused")
  }
  st <- prepare_station(cfg, station)
  have <- function(sp) unique(st$df$month[st$df$split == sp])
  months <- sort(Reduce(intersect, list(have("train"), have("val"), have("test"), cfg$months)))
  if (length(setdiff(cfg$months, months)))
    log_msg("months skipped (no usable data in train, validation or test): ", paste(setdiff(cfg$months, months), collapse = ", "))
  if (!length(months)) stop("No calendar month has train, validation and test data", call. = FALSE)
  jobs <- expand.grid(month = months, K = cfg$K)[, 2:1]
  n <- nrow(jobs)
  log_msg(sprintf("plan: %d K value(s) x %d month(s) = %d job(s); horizons %s min; %d test origins x %d paths, %d validation origins x %d paths; %d worker(s)",
                  length(cfg$K), length(months), n, paste(cfg$report_horizons, collapse = "/"),
                  cfg$n_origins, cfg$n_samples, cfg$val_origins, cfg$val_samples, min(cfg$workers, n)))
  out <- run_parallel(n, function(i) run_job(st, cfg, jobs$K[i], jobs$month[i], i, n, key), cfg$workers)
  lost <- !vapply(out, function(x) is.list(x) && !is.null(x$status), TRUE)
  if (any(lost)) {
    log_msg("WARNING: ", sum(lost), " job(s) returned nothing (killed or crashed); rerun to retry them")
    out[lost] <- lapply(which(lost), function(i) list(status = data.frame(K = jobs$K[i], month = jobs$month[i],
      status = "error: job returned nothing", seconds = NA_real_, n_train = NA_integer_, n_val = NA_integer_, n_origins = NA_integer_)))
  }
  bind <- function(name) {
    x <- Filter(Negate(is.null), lapply(out, `[[`, name))
    if (length(x)) cbind(station = station, do.call(rbind, x)) else NULL
  }
  tabs <- list(scores = bind("scores"), regimes = cbind(station = station, st$reg$table), pit = bind("pit"),
               fits = bind("fits"), timing = bind("timing"), jobs = bind("status"),
               data_stages = cbind(station = station, st$stages))
  if (is.null(tabs$scores)) stop("Every monthly job failed; see the log", call. = FALSE)
  for (nm in names(tabs)) if (!is.null(tabs[[nm]])) atomic_write_csv(tabs[[nm]], file.path(sdir, paste0(nm, ".csv")))
  failed <- !job_done(tabs$jobs$status)
  if (any(failed)) log_msg("WARNING: ", sum(failed), " of ", n, " job(s) failed; rerun to retry them")
  else writeLines(key, marker)
  log_msg("DONE")
  if (any(failed)) "failed" else "completed"
}

# stations one after another (data is loaded once per station); (K x month) jobs run in parallel
run_all <- function(cfg) {
  status <- character()
  for (s in cfg$stations) {
    status[s] <- tryCatch(run_station(cfg, s), error = function(e) {
      options(solar_tag = s)
      log_msg("ERROR: ", conditionMessage(e))
      "error"
    })
  }
  for (nm in c("scores", "regimes", "pit", "fits", "timing", "jobs", "data_stages")) {
    fs <- file.path(cfg$output_dir, "stations", cfg$stations, paste0(nm, ".csv"))
    fs <- fs[file.exists(fs)]
    if (length(fs)) atomic_write_csv(do.call(rbind, lapply(fs, utils::read.csv, check.names = FALSE)),
                                     file.path(cfg$output_dir, paste0("all_stations_", nm, ".csv")))
  }
  utils::write.csv(data.frame(station = names(status), status = unname(status)),
                   file.path(cfg$output_dir, "station_status.csv"), row.names = FALSE)
  if (any(status %in% c("error", "failed")))
    warning("Stations with errors or failed jobs: ", paste(names(status)[status %in% c("error", "failed")], collapse = ", "), call. = FALSE)
  invisible(status)
}
