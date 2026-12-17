# Loading a station, sky regimes, and the windows of one calendar month.
# Nothing is interpolated: a window never crosses a gap in the UTC minutes, a month or a split.

fmt_secs <- function(x) {
  x <- round(x)
  sprintf("%02d:%02d:%02d", x %/% 3600, (x %% 3600) %/% 60, x %% 60)
}
# one line per message: wall time, time since the station started, tag (station / job)
log_msg <- function(...) {
  t0 <- getOption("solar_t0", NULL)
  el <- if (is.null(t0)) "" else paste0(" +", fmt_secs(as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  tag <- getOption("solar_tag", "")
  message(sprintf("[%s%s]%s %s", format(Sys.time(), "%H:%M:%S"), el,
                  if (nzchar(tag)) paste0(" ", tag, " |") else "", paste0(...)))
}

split_levels <- c("train", "val", "test")
count_splits <- function(split) as.integer(table(factor(split, levels = split_levels)))
format_stage_counts <- function(stages) {
  paste(vapply(names(stages), function(nm) {
    n <- stages[[nm]]
    sprintf("%s [train=%d, val=%d, test=%d]", nm, n[1], n[2], n[3])
  }, character(1)), collapse = "; ")
}

# GHI over clear-sky GHI must be of order one at midday; a median near 60 means the clear-sky
# column is Wh/m2 per minute instead of W/m2.
check_clear_sky_units <- function(df, station) {
  for (s in split_levels) {
    ii <- df$split == s & df$zen <= 60 & df$ghi > 200 & df$cs > 0
    if (sum(ii) < 100) next
    r <- stats::median(df$ghi[ii] / df$cs[ii])
    log_msg(sprintf("unit check, split %s: median midday GHI/clear-sky = %.3f (%d rows)", s, r, sum(ii)))
    if (!is.finite(r) || r < 0.3 || r > 2.5)
      stop(sprintf(paste0("Unit check failed for station %s, split '%s': median midday GHI / clear-sky ",
                          "GHI = %.2f (expected about 1). The clear-sky column is probably in Wh/m2 per ",
                          "minute instead of W/m2 (ratio near 60); regenerate the station CSVs."),
                   station, s, r), call. = FALSE)
  }
  invisible(TRUE)
}

station_files <- function(cfg, station = "([a-z0-9]+)") {
  pat <- sub("{station}", station, cfg$file_pattern, fixed = TRUE)
  list.files(cfg$data_dir, pattern = pat, full.names = TRUE, ignore.case = TRUE)
}

find_stations <- function(cfg) {
  files <- basename(station_files(cfg))
  pat <- sub("{station}", "([a-z0-9]+)", cfg$file_pattern, fixed = TRUE)
  sort(unique(sub(pat, "\\1", files, ignore.case = TRUE)))
}

required_columns <- c("date_time_utc", "ghi_w_m2", "clear_sky_ghi_w_m2", "zenith_angle_deg", "split")

# BSRN quality-control columns written by bsrn_mcclear_aligned_qc.R (1 = failed, 0 = passed).
# qc_filter "ghi" keeps minutes whose GHI passes its own physically-possible and extremely-rare
# limits; "strict" also requires the closure and diffuse-ratio comparisons (ghi_qc_ok == 1), which
# can fail on genuine minutes during fast cloud transitions; "none" applies no BSRN QC.
qc_columns <- function(cfg) {
  switch(cfg$qc_filter, none = character(), ghi = c("qc_ghi_ppl", "qc_ghi_erl"), strict = "ghi_qc_ok",
         stop("qc_filter must be none, ghi or strict", call. = FALSE))
}
qc_pass <- function(q, cfg) {
  if (cfg$qc_filter == "none") return(rep(TRUE, nrow(q)))
  if (cfg$qc_filter == "strict") return(!is.na(q$ghi_qc_ok) & q$ghi_qc_ok == 1)
  !is.na(q$qc_ghi_ppl) & q$qc_ghi_ppl == 0 & !is.na(q$qc_ghi_erl) & q$qc_ghi_erl == 0
}

# Read only the needed columns of one station-year file (data.table::fread when installed: the
# QC files have about 60 columns and one row per minute, so this is the main loading cost).
read_station_file <- function(path, cols) {
  if (requireNamespace("data.table", quietly = TRUE)) {
    hdr <- names(data.table::fread(path, nrows = 0L))
    miss <- setdiff(cols, hdr)
    if (length(miss)) stop(basename(path), " is missing: ", paste(miss, collapse = ", "), call. = FALSE)
    return(as.data.frame(data.table::fread(path, select = cols, colClasses = list(character = "date_time_utc"),
                                           showProgress = FALSE)))
  }
  hdr <- names(utils::read.csv(path, nrows = 1, check.names = FALSE))
  miss <- setdiff(cols, hdr)
  if (length(miss)) stop(basename(path), " is missing: ", paste(miss, collapse = ", "), call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                  colClasses = ifelse(hdr %in% cols, NA, "NULL"))
}

# One row per usable daylight minute with the clear-sky index kc, split, continuous segment id,
# one-minute change dkc (NA at the first minute of a segment), month and year-month.
load_station <- function(cfg, station) {
  files <- station_files(cfg, station)
  if (!length(files)) stop("No station-year files found for station: ", station, call. = FALSE)
  log_msg("reading ", length(files), " file(s): ", paste(basename(files), collapse = ", "))
  qcc <- qc_columns(cfg)
  raw <- tryCatch(do.call(rbind, lapply(files, read_station_file, cols = c(required_columns, qcc))),
                  error = function(e) {
                    if (length(qcc) && grepl("is missing: .*qc", conditionMessage(e)))
                      stop(conditionMessage(e), ". These files have no BSRN QC flags: regenerate them with ",
                           "bsrn_mcclear_aligned_qc.R, or set qc_filter: none in the config.", call. = FALSE)
                    stop(e)
                  })
  time <- as.POSIXct(raw$date_time_utc, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  if (anyNA(time)) stop("Invalid UTC timestamps in station ", station, call. = FALSE)
  df <- data.frame(time = time, ghi = suppressWarnings(as.numeric(raw$ghi_w_m2)),
                   cs = suppressWarnings(as.numeric(raw$clear_sky_ghi_w_m2)),
                   zen = suppressWarnings(as.numeric(raw$zenith_angle_deg)),
                   split = tolower(as.character(raw$split)), stringsAsFactors = FALSE)
  df$qc_ok <- qc_pass(raw[qcc], cfg)
  rm(raw)
  if (any(!df$split %in% c("train", "validation", "val", "test")))
    stop("Split column must contain train, validation/val, and test", call. = FALSE)
  df$split[df$split == "validation"] <- "val"
  df <- df[order(df$time), ]
  df <- df[!duplicated(df$time), ]
  stages <- list(read = count_splits(df$split))
  log_msg(sprintf("read %d rows; rows per split: train=%d val=%d test=%d", nrow(df),
                  stages$read[1], stages$read[2], stages$read[3]))
  minute <- as.numeric(df$time) / 60

  finite_zen <- is.finite(df$zen)
  daylight <- finite_zen & df$zen <= cfg$zenith_max
  positive_cs <- is.finite(df$cs) & df$cs > cfg$clear_sky_min
  keep <- is.finite(df$ghi) & positive_cs & daylight
  if (!any(keep)) {
    rng <- function(x) { x <- x[is.finite(x)]; if (!length(x)) "none" else paste(format(range(x), scientific = FALSE, trim = TRUE), collapse = " to ") }
    stop("No usable daylight rows remain for station ", station, ". Rows=", nrow(df),
         "; finite GHI=", sum(is.finite(df$ghi)), "; finite clear_sky_GHI=", sum(is.finite(df$cs)),
         "; finite zenith=", sum(finite_zen), "; clear_sky_GHI > ", cfg$clear_sky_min, "=", sum(positive_cs),
         "; zenith <= ", cfg$zenith_max, "=", sum(daylight), ". Ranges: GHI=", rng(df$ghi),
         "; clear_sky_GHI=", rng(df$cs), "; zenith=", rng(df$zen),
         ". Check the station CSV column values and units.", call. = FALSE)
  }
  df <- df[keep, , drop = FALSE]; minute <- minute[keep]
  stages$daylight <- count_splits(df$split)
  check_clear_sky_units(df, station)
  log_msg("daylight filter kept ", nrow(df), " rows")

  # BSRN quality control of the measured GHI (see qc_filter); a removed minute breaks its segment
  keep <- df$qc_ok
  if (!any(keep)) stop("The BSRN QC filter (", cfg$qc_filter, ") removed every daylight row of station ", station,
                       call. = FALSE)
  df <- df[keep, , drop = FALSE]; minute <- minute[keep]
  stages$qc <- count_splits(df$split)
  log_msg(sprintf("BSRN QC filter (%s) kept %d of %d daylight rows (%.2f%% removed)", cfg$qc_filter, nrow(df),
                  sum(stages$daylight), 100 * (1 - nrow(df) / sum(stages$daylight))))

  df$kc <- df$ghi / df$cs
  keep <- is.finite(df$kc) & df$kc >= cfg$kc_min & df$kc <= cfg$kc_max
  if (!any(keep)) {
    fk <- is.finite(df$kc)
    stop("All daylight rows were removed by the clear-sky-index filter for station ", station,
         ". Daylight rows=", nrow(df), "; finite kc=", sum(fk), "; kc range=",
         if (any(fk)) paste(format(range(df$kc[fk]), scientific = FALSE), collapse = " to ") else "none",
         "; permitted range=[", cfg$kc_min, ", ", cfg$kc_max, "].", call. = FALSE)
  }
  df <- df[keep, , drop = FALSE]; minute <- minute[keep]
  stages$kc_filter <- count_splits(df$split)
  log_msg("clear-sky-index filter kept ", nrow(df), " rows; median kc = ", sprintf("%.3f", stats::median(df$kc)))

  # a segment is continuous only when consecutive kept rows are exactly one UTC minute apart
  df$seg <- cumsum(c(TRUE, diff(minute) != 1))
  df <- df[stats::ave(df$kc, df$seg, FUN = length) >= cfg$min_segment_minutes, , drop = FALSE]
  stages$segments <- count_splits(df$split)
  log_msg("continuous-segment filter kept ", nrow(df), " rows")
  if (!nrow(df)) stop("No continuous segment remains for station ", station, ". Rows per split after each stage: ",
                      format_stage_counts(stages), ".", call. = FALSE)
  if (!all(split_levels %in% df$split))
    stop("Station ", station, " lacks split(s): ", paste(setdiff(split_levels, df$split), collapse = ", "),
         ". Rows per split after each stage: ", format_stage_counts(stages), ".", call. = FALSE)

  n <- nrow(df)
  df$dkc <- c(NA_real_, diff(df$kc))
  df$dkc[c(TRUE, df$seg[-1] != df$seg[-n])] <- NA
  lt <- as.POSIXlt(df$time, tz = "UTC")
  df$month <- lt$mon + 1L
  df$ym <- (lt$year + 1900L) * 100L + df$month
  days <- as.integer(df$time) %/% 86400L
  log_msg("rows per split after all filters: ", format_stage_counts(stages["segments"]), "; days per split: ",
          paste(sprintf("%s=%d", split_levels, vapply(split_levels, function(s) length(unique(days[df$split == s])), 1L)), collapse = " "))
  df <- df[c("time", "split", "kc", "seg", "dkc", "month", "ym")]
  df$row <- seq_len(n)
  rownames(df) <- NULL
  # rows per split after each filtering stage, for the data section of the paper
  attr(df, "stages") <- data.frame(stage = rep(names(stages), each = 3L), split = split_levels,
                                   rows = unlist(stages, use.names = FALSE), row.names = NULL)
  df
}

# the L values ending at each row idx, one window per row
lag_matrix <- function(x, idx, L) matrix(x[outer(idx, (L - 1):0, "-")], nrow = length(idx), ncol = L)

# Sky regimes: k-means on (mean kc, sd kc, mean |one-minute change|) of the last lmax minutes,
# fitted on training windows only. Regime 1 is the clearest sky. Adds `regime` to df (NA where
# the row has no full history in its segment) and returns it with the regime table.
fit_regimes <- function(df, cfg) {
  L <- cfg$lmax; n <- nrow(df)
  has_hist <- seq_len(n) >= L
  has_hist[has_hist] <- df$seg[seq_len(n)[has_hist] - L + 1] == df$seg[seq_len(n)[has_hist]]
  i <- which(df$split == "train" & has_hist)
  if (length(i) < 100 * cfg$n_regimes) stop("Too few training windows for the regimes", call. = FALSE)
  set.seed(cfg$seed)
  if (length(i) > cfg$regime_max_windows) i <- sort(sample(i, cfg$regime_max_windows))
  Fm <- regime_feats(df$kc, i, L)
  colnames(Fm) <- c("mean_kc", "sd_kc", "mean_abs_step")
  centre <- colMeans(Fm)
  spread <- apply(Fm, 2, stats::sd)
  spread[!is.finite(spread) | spread == 0] <- 1
  km <- stats::kmeans(scale(Fm, centre, spread), centers = cfg$n_regimes, nstart = 25, iter.max = 100)
  ord <- order(km$centers[, "mean_kc"], decreasing = TRUE)
  centres <- km$centers[ord, , drop = FALSE]
  raw_centres <- sweep(sweep(centres, 2, spread, "*"), 2, centre, "+")
  tab <- data.frame(regime = seq_len(cfg$n_regimes), raw_centres,
                    share_of_training_windows = km$size[ord] / sum(km$size), row.names = NULL)
  df$regime <- NA_integer_
  df$regime[has_hist] <- regime_assign(df$kc, which(has_hist), L, centre, spread, centres)
  list(df = df, reg = list(centre = centre, spread = spread, centres = centres, table = tab))
}

# Windows of calendar month `month`: train = that month in the training years, val = the
# validation year (tuning only), test = the test year (scored once). Bin edges, bin pools and
# step pools use the training month only. Only rows of this month are needed, so the station
# data is cut to it first; segment ids keep windows from joining rows that are not consecutive.
build_month <- function(df, cfg, K, month) {
  L <- cfg$lmax; H <- cfg$horizon
  Lw <- max(cfg$markov_orders, cfg$kernel_m)        # bins the models read; L is only for validity
  d <- df[df$month == month, , drop = FALSE]
  n <- nrow(d)
  in_train <- d$split == "train"
  if (sum(in_train) < cfg$min_month_rows)
    stop("Too few training rows in month ", month, ": ", sum(in_train), call. = FALSE)
  kc_tr <- d$kc[in_train]
  edges <- unname(stats::quantile(kc_tr, seq_len(K - 1) / K, names = FALSE))
  if (anyDuplicated(edges)) stop("Duplicate level quantile edges in month ", month, "; reduce K", call. = FALSE)
  lev <- findInterval(d$kc, edges) + 1L
  pools <- split(kc_tr, factor(lev[in_train], levels = seq_len(K)))
  if (any(lengths(pools) == 0)) stop("Empty level bin in month ", month, "; reduce K", call. = FALSE)
  # one-minute changes of the training month by (current bin, next bin), as sparse pools
  u <- which(in_train[-n] & in_train[-1] & d$seg[-n] == d$seg[-1])
  cell <- (lev[u] - 1L) * K + lev[u + 1L]
  step_val <- d$dkc[u + 1L][order(cell)]
  bins <- list(K = K, month = month, Lw = Lw, edges = edges, atoms = vapply(pools, mean, numeric(1)),
               bounds = cbind(lo = c(min(kc_tr), edges), hi = c(edges, max(kc_tr))),
               pool_ptr = c(0L, cumsum(lengths(pools))), pool_val = unlist(pools, use.names = FALSE),
               step_ptr = c(0L, cumsum(tabulate(cell, K * K))), step_val = step_val)

  if (n <= L + H) stop("Insufficient windows in month ", month, call. = FALSE)
  # target at e + 1, history e - L + 1 .. e: one segment and one calendar month
  # (FIX: the segment test used row e - L, i.e. it required L + 1 minutes of history)
  e <- L:(n - 1)
  e <- e[d$seg[e - L + 1] == d$seg[e + 1] & d$ym[e - L + 1] == d$ym[e + 1]]
  win <- function(sp) {
    idx <- e[d$split[e + 1] == sp]
    list(W = lag_matrix(lev, idx, Lw), y = lev[idx + 1L], kc = d$kc[idx + 1L])
  }
  train <- win("train")
  val <- win("val")
  if (length(val$y) > cfg$val_max) {
    k <- unique(round(seq(1, length(val$y), length.out = cfg$val_max)))
    val <- list(W = val$W[k, , drop = FALSE], y = val$y[k], kc = val$kc[k])
  }
  # forecast origins need all H future minutes in the same segment and month
  origins <- function(sp, max_n) {
    org <- L:(n - H)
    org <- org[d$seg[org - L + 1] == d$seg[org + H] & d$ym[org - L + 1] == d$ym[org + H] & d$split[org] == sp]
    if (length(org) > max_n) org <- org[unique(round(seq(1, length(org), length.out = max_n)))]
    list(W = lag_matrix(lev, org, Lw), kc0 = d$kc[org], row = d$row[org], time = d$time[org],
         regime = d$regime[org],
         Y = matrix(d$kc[rep(org, H) + rep(seq_len(H), each = length(org))], nrow = length(org), ncol = H))
  }
  test <- origins("test", cfg$n_origins)
  vorg <- origins("val", cfg$val_origins)
  if (!length(train$y) || !length(val$y) || !length(test$row) || !length(vorg$row))
    stop("Insufficient windows in month ", month, ": train=", length(train$y), " val=", length(val$y),
         " test origins=", length(test$row), " validation origins=", length(vorg$row), call. = FALSE)
  # bins$prior_mod (the prior chain of the kernel) is set in run_month after the Markov selection
  list(bins = bins, train = train, val = val, test = test, vorg = vorg)
}
