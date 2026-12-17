#!/usr/bin/env Rscript

# figures, tables and LaTeX number macros for the Results section
#
# Usage:   Rscript paper_outputs.R <results_dir> <variant_dir> [<paper_dir> [<project_dir>]]
#   results_dir : output_dir of the main run (kernel_prior: 1, e.g. results_qc). Every figure, table
#                 and number of the paper comes from this run, except the variant below. Read while
#                 the run is still going: every station whose stations/<code>/ tables are complete is used.
#   variant_dir : output_dir of the variant run (kernel_prior: best, e.g. results_v3). Only its Kernel
#                 model is used (the Kernel model with the order-selected prior, "Kernel-osp"); its
#                 Markov-best and PeEn must equal those of the main run and are checked. "none" = no variant.
#   paper_dir   : LaTeX folder (default "."). The script writes
#                   figures/   fig1_station_map, fig2_skill, fig3_stations, fig4_regimes,
#                              fig5_calibration, fig6_example  (PDF, plus PNG previews)
#                   tables/    tab_stations.tex, tab_main.tex, and results_macros.tex: every
#                              number quoted in the text, as \res{key} (see the file itself)
#                   supplement/ metrics_station_month.csv, pit_counts.csv, run_manifest.txt
#   project_dir : forecasting project (R/, src/, data) - only for the example figure; without
#                 it fig6 is skipped and everything else is built.

args     <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Usage: Rscript paper_outputs.R <results_dir> <variant_dir|none> [<paper_dir> [<project_dir>]]")
res_dir  <- args[1]
var_dir  <- if (args[2] %in% c("none", "-", "")) NA_character_ else args[2]
out_dir  <- if (length(args) >= 3) args[3] else "."
proj_dir <- if (length(args) >= 4) args[4] else NA_character_
fig_dir  <- file.path(out_dir, "figures")
tab_dir  <- file.path(out_dir, "tables")
sup_dir  <- file.path(out_dir, "supplement")
for (d in c(fig_dir, tab_dir, sup_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------ settings --
TEXTW   <- 6.5                       # cas-sc text width (in), measured on the compiled PDF; every figure at \linewidth
K_CHOICE   <- Sys.getenv("K_CHOICE", "all")
EX_STATION <- Sys.getenv("EX_STATION", "cab")
DROP_STATIONS <- strsplit(Sys.getenv("DROP_STATIONS", ""), "[, ]+")[[1]]   # e.g. DROP_STATIONS=daa: left out of every output
EX_H     <- 5L                       # lead time of the time-series panel (min)
EX_SPAN  <- 120L                     # length of the example window (consecutive minutes)
EX_SHOW  <- 60L                      # simulated paths drawn per fan panel
EX_PAST  <- 20L                      # minutes of history drawn left of each fan
CAL_YLIM <- 8                        # Fig. 5: y axis from -CAL_YLIM to +CAL_YLIM in both panels (widened if data exceed)
R4_H     <- c(5L, 10L)               # Fig. 4, second row: lead times of the R4 scatter panels
EX_GAP   <- 15L                      # minimum distance between the origins A, B and C (min)
EX_QB    <- 0.95                     # B: drop over the next EX_H min at this quantile of the drops of all test origins
EX_R1    <- c(0.25, 0.5)             # window: share of its origins in the clear regime R1 (min, max)
EX_SPREAD <- 80L                     # A, B and C lie within this many minutes; the window is centred on them
EX_NOON  <- 3                        # window: every origin within this many hours of local solar noon
EX_CORE  <- 0.99                     # window: every observation inside this central share of the test values

MODELS <- c("Persistence", "PeEn", "Markov-1", "Markov-best", "Kernel")
ENS    <- c("Kernel", "Markov-best", "PeEn")
VAR    <- "Kernel-osp"               # variant: the Kernel model with the order-selected prior (variant_dir)
MKEY   <- c(Persistence = "persistence", PeEn = "peen", `Markov-1` = "markov1",
            `Markov-best` = "markovbest", Kernel = "kernel", `Kernel-noprior` = "noprior", `Kernel-osp` = "osp")
MEDC <- "#CC79A7"                    # Kernel median in the example figure (not the interval colour)
COL <- c(Persistence = "#999999", PeEn = "#000000", `Markov-1` = "#009E73",
         `Markov-best` = "#D55E00", Kernel = "#0072B2", `Kernel-noprior` = "#56B4E9", `Kernel-osp` = "#0072B2")
PCH <- c(PeEn = 23, `Markov-1` = 22, `Markov-best` = 24, Kernel = 21, `Kernel-noprior` = 25, `Kernel-osp` = 21)

# Station metadata (BSRN station table). Unknown codes get placeholders.
META <- data.frame(
  code  = c("abs", "cab", "gob", "asp", "iza", "tam", "par", "run", "lrc", "flo", "pay", "xia",
            "sbo", "daa", "kwa", "syo", "tor"),
  name  = c("Abashiri", "Cabauw", "Gobabeb", "Alice Springs", "Iza\\~na", "Tamanrasset",
            "Paramaribo", "La R\\'eunion", "Langley", "Florian\\'opolis", "Payerne", "Xianghe",
            "Sede Boqer", "De Aar", "Kwajalein", "Syowa", "T\\~oravere"),
  plain = c("Abashiri", "Cabauw", "Gobabeb", "Alice Springs", "Izana", "Tamanrasset",
            "Paramaribo", "La Reunion", "Langley", "Florianopolis", "Payerne", "Xianghe",
            "Sede Boqer", "De Aar", "Kwajalein", "Syowa", "Toravere"),
  kg    = c("Dfb", "Cfb", "BWh", "BWh", "Csb", "BWh", "Af", "Am", "Cfa", "Cfa", "Dfb", "Dwa",
            "BWh", "BSk", "Af", "EF", "Dfb"),
  lat   = c(44.02, 51.97, -23.56, -23.80, 28.31, 22.79, 5.81, -20.90, 37.10, -27.60, 46.81,
            39.75, 30.86, -30.67, 8.72, -69.01, 58.26),
  lon   = c(144.28, 4.93, 15.04, 133.89, -16.50, 5.53, -55.21, 55.48, -76.39, -48.52, 6.94,
            116.96, 34.78, 23.99, 167.73, 39.58, 26.46),
  elev  = c(38, 0, 407, 547, 2373, 1385, 4, 116, 7, 11, 491, 32, 500, 1287, 10, 18, 70),
  train = c("2022--23", "2022--23", "2022--23", "2015--16", "2022--23", "2022--23", "2022--23",
            "2022--23", "2022--23", "2017--18", "2022--23", "2008--09", "2008--09", "2016--17",
            "2012--13", "2022--23", "2017--18"),
  val   = c("2024", "2024", "2024", "2017", "2024", "2024", "2024", "2024", "2024", "2019",
            "2024", "2010", "2010", "2018", "2014", "2024", "2019"),
  test  = c("2025", "2025", "2025", "2018", "2025", "2025", "2025", "2025", "2025", "2020",
            "2025", "2011", "2011", "2019", "2015", "2025", "2020"),
  stringsAsFactors = FALSE)
meta_of <- function(codes) {
  m <- META[match(codes, META$code), ]
  miss <- is.na(m$code)
  if (any(miss)) {
    m$code[miss] <- codes[miss]; m$name[miss] <- codes[miss]; m$plain[miss] <- codes[miss]
    m$kg[miss] <- "--"; m$train[miss] <- "--"; m$val[miss] <- "--"; m$test[miss] <- "--"
  }
  rownames(m) <- NULL
  m
}

# ------------------------------------------------------------------- reading --
DATA_EXCLUSION <- "^(skipped|error: (Too few training rows|Insufficient windows|Duplicate level quantile edges|Empty level bin))"
read_results <- function(res_dir) {
  need <- c("scores", "fits", "regimes", "jobs", "pit")
  opt  <- c("timing", "data_stages")
  sdir <- file.path(res_dir, "stations")
  out <- list(); used <- character(); skipped <- character()
  if (dir.exists(sdir)) {
    for (s in sort(basename(list.dirs(sdir, recursive = FALSE)))) {
      if (s %in% DROP_STATIONS) { skipped[s] <- "left out (DROP_STATIONS)"; next }
      f <- function(n) file.path(sdir, s, paste0(n, ".csv"))
      if (!all(file.exists(f(need)))) { skipped[s] <- "not finished"; next }
      J <- read.csv(f("jobs"), stringsAsFactors = FALSE)
      bad <- !grepl("^(ok|reused)", J$status) & !grepl(DATA_EXCLUSION, J$status)
      if (any(bad)) { skipped[s] <- sprintf("%d failed job(s)", sum(bad)); next }
      used <- c(used, s)
      for (n in c(need, opt)) if (file.exists(f(n)))
        out[[n]] <- rbind(out[[n]], read.csv(f(n), check.names = FALSE, stringsAsFactors = FALSE))
    }
  } else {
    for (n in c(need, opt)) {
      p <- file.path(res_dir, paste0("all_stations_", n, ".csv"))
      if (file.exists(p)) out[[n]] <- read.csv(p, check.names = FALSE, stringsAsFactors = FALSE)
      if (!is.null(out[[n]]$station)) out[[n]] <- out[[n]][!out[[n]]$station %in% DROP_STATIONS, , drop = FALSE]
    }
    used <- sort(unique(out$scores$station))
    for (s in intersect(DROP_STATIONS, META$code)) skipped[s] <- "left out (DROP_STATIONS)"
  }
  if (!length(used) || is.null(out$scores)) stop("No complete station found in ", res_dir)
  out$used <- used; out$skipped <- skipped
  out
}
R <- read_results(res_dir)
S <- R$scores; Fi <- R$fits; Rg <- R$regimes; J <- R$jobs; P <- R$pit
S$regime <- as.character(S$regime)
message("Stations used (", length(R$used), "): ", paste(R$used, collapse = ", "))
if (length(R$skipped)) message("Stations not used: ", paste(names(R$skipped), R$skipped, sep = " = ", collapse = "; "))

cfg <- NULL
if (file.exists(file.path(res_dir, "config_resolved.yml")) && requireNamespace("yaml", quietly = TRUE)) {
  cfg <- yaml::read_yaml(file.path(res_dir, "config_resolved.yml"))
  for (nm in names(cfg)) if (is.list(cfg[[nm]]) && length(cfg[[nm]]) &&
                             all(vapply(cfg[[nm]], function(v) is.numeric(v) && length(v) == 1L, logical(1))))
    cfg[[nm]] <- unlist(cfg[[nm]], use.names = FALSE)
}
M_ENS <- if (!is.null(cfg$n_samples)) cfg$n_samples else 200
N_MONTHS_CFG <- if (!is.null(cfg$months)) length(cfg$months) else 12
T80 <- 100 * 0.80 * (M_ENS - 1) / (M_ENS + 1)
T95 <- 100 * 0.95 * (M_ENS - 1) / (M_ENS + 1)
HZ  <- sort(unique(S$horizon))

sm_key <- function(x) paste(x$station, x$month, sep = "_")

# --------------------------------------------------- K chosen on validation --
K_avail <- sort(unique(as.integer(Fi$K)))
K_cand  <- if (identical(K_CHOICE, "all")) K_avail else intersect(as.integer(strsplit(K_CHOICE, ",")[[1]]), K_avail)
if (!length(K_cand)) stop("K_CHOICE = ", K_CHOICE, " matches none of the K in the results: ", paste(K_avail, collapse = ", "))
# K with the lowest mean validation ratio over the station-months that have every candidate K
choose_K <- function(Fi, m) {
  fk <- unique(Fi[Fi$K %in% K_cand, c("station", "month", "K")])
  cnt <- aggregate(K ~ station + month, fk, length)
  ck <- sm_key(cnt[cnt$K == length(K_cand), ])
  VF <- Fi[Fi$K %in% K_cand & sm_key(Fi) %in% ck & Fi$chosen == m, ]
  z <- aggregate(val_ms_ratio ~ K, VF, mean)
  list(K = z$K[which.min(z$val_ms_ratio)], key = ck)
}
K_k <- choose_K(Fi, "Kernel")$K; K_m <- choose_K(Fi, "Markov-best")$K
cand_key <- choose_K(Fi, "Kernel")$key
message(sprintf("K chosen on validation among {%s}: Kernel %d, Markov-best %d", paste(K_cand, collapse = ","), K_k, K_m))

# ------------------------------------------------ matched primary comparison --
HAS_NOPRIOR <- any(S$model == "Kernel-noprior" & S$K == K_k)
pick <- data.frame(model = c(MODELS, if (HAS_NOPRIOR) "Kernel-noprior"),
                   K = c(K_k, K_k, K_k, K_m, K_k, if (HAS_NOPRIOR) K_k))
Sel <- merge(S, pick, by = c("model", "K"))
Sel <- Sel[sm_key(Sel) %in% cand_key, ]
mc  <- aggregate(model ~ station + month, Sel[Sel$regime == "all", ], function(x) length(unique(x)))
full_key <- sm_key(mc[mc$model == nrow(pick), ])
Sel <- Sel[sm_key(Sel) %in% full_key, ]
if (!nrow(Sel)) stop("No station-month has all models at the chosen K")
ST  <- intersect(c(META$code, sort(setdiff(unique(Sel$station), META$code))), unique(Sel$station))
NS  <- length(ST)
NSM <- length(full_key)
N_ORIG <- sum(Sel$n[Sel$regime == "all" & Sel$model == "PeEn" & Sel$horizon == HZ[1]])

metric_pool <- function(d, keys) {
  d$w_crps <- d$n * d$crps; d$w_se <- d$n * d$rmse^2; d$w_y <- d$n * d$ymean
  d$w_c80 <- d$n * d$coverage80_pct; d$w_c95 <- d$n * d$coverage95_pct
  d$w_w80 <- d$n * d$width80; d$w_w95 <- d$n * d$width95; d$w_mae <- d$n * d$mae
  wc <- c("n", "w_crps", "w_se", "w_y", "w_c80", "w_c95", "w_w80", "w_w95", "w_mae")
  a <- aggregate(d[wc], d[keys], sum)
  a$crps <- a$w_crps / a$n; a$rmse <- sqrt(a$w_se / a$n); a$mae <- a$w_mae / a$n; a$ymean <- a$w_y / a$n
  a$nrmse_pct <- 100 * a$rmse / a$ymean
  a$coverage80_pct <- a$w_c80 / a$n; a$coverage95_pct <- a$w_c95 / a$n
  a$width80 <- a$w_w80 / a$n; a$width95 <- a$w_w95 / a$n
  a[setdiff(names(a), wc[-1])]
}
Stn <- metric_pool(Sel[Sel$regime == "all", ], c("station", "model", "horizon"))
crps_of <- function(m, h) { z <- Stn[Stn$model == m & Stn$horizon == h, ]; setNames(z$crps, z$station)[ST] }
sskill  <- function(a, b, h) 100 * (1 - crps_of(a, h) / crps_of(b, h))
infer <- function(x) {
  x <- x[is.finite(x)]; n <- length(x); w <- sum(x > 0)
  ci <- if (n >= 2 && stats::sd(x) > 0) stats::t.test(x)$conf.int else c(NA, NA)
  c(mean = if (n) mean(x) else NA, lo = ci[1], hi = ci[2], won = w, n = n,
    p = if (n) stats::binom.test(w, n)$p.value else NA)
}
MODS_PRESENT <- pick$model
INF <- list()
for (m in setdiff(MODS_PRESENT, "PeEn")) for (h in HZ) INF[[paste(m, "PeEn", h)]] <- infer(sskill(m, "PeEn", h))
for (h in HZ) INF[[paste("Kernel", "Markov-best", h)]] <- infer(sskill("Kernel", "Markov-best", h))
inf <- function(a, b, h, what) INF[[paste(a, b, h)]][[what]]
mean_of <- function(m, h, what) mean(Stn[Stn$model == m & Stn$horizon == h, what])

# station descriptors from the regime fit (share-weighted over the four regimes)
Rg <- Rg[Rg$station %in% ST, ]
kmean  <- sapply(split(Rg, Rg$station), function(d) sum(d$share_of_training_windows * d$mean_kc))[ST]
dkmean <- sapply(split(Rg, Rg$station), function(d) sum(d$share_of_training_windows * d$mean_abs_step))[ST]
rshare <- tapply(Rg$share_of_training_windows, list(Rg$station, Rg$regime), sum)[ST, , drop = FALSE]
n_months <- table(factor(unique(Sel[Sel$regime == "all", c("station", "month")])$station, levels = ST))

# regimes: skill against same-regime PeEn
RS <- metric_pool(Sel[Sel$regime %in% as.character(1:4), ], c("station", "regime", "model", "horizon"))
reg_skill <- function(g, m, h) {
  a <- RS[RS$regime == g & RS$model == m & RS$horizon == h, c("station", "crps")]
  b <- RS[RS$regime == g & RS$model == "PeEn" & RS$horizon == h, c("station", "crps")]
  z <- merge(a, b, by = "station"); 100 * (1 - z$crps.x / z$crps.y)
}
REG <- do.call(rbind, lapply(as.character(1:4), function(g) do.call(rbind, lapply(c("Kernel", "Markov-best"), function(m)
  do.call(rbind, lapply(HZ, function(h) { v <- reg_skill(g, m, h)
    data.frame(regime = g, model = m, horizon = h, skill = if (length(v)) mean(v) else NA, won = sum(v > 0), n = length(v)) }))))))
reg_n <- aggregate(n ~ regime, Sel[Sel$model == "PeEn" & Sel$horizon == HZ[1] & Sel$regime %in% as.character(1:4), ], sum)
reg_share <- setNames(100 * reg_n$n / sum(reg_n$n), reg_n$regime)[as.character(1:4)]

# calibration and sharpness (station means)
cal_rel <- function(models, ref) {
  z <- merge(Stn[Stn$model %in% models, ], Stn[Stn$model == ref, c("station", "horizon", "width80", "width95")],
             by = c("station", "horizon"), suffixes = c("", "_pe"))
  z
}
Cal <- cal_rel(ENS, "PeEn")
Cal$x80 <- Cal$coverage80_pct - T80; Cal$x95 <- Cal$coverage95_pct - T95
Cal$rw80 <- 100 * (Cal$width80 / Cal$width80_pe - 1); Cal$rw95 <- 100 * (Cal$width95 / Cal$width95_pe - 1)
CAL <- aggregate(Cal[c("x80", "x95", "rw80", "rw95")], Cal[c("model", "horizon")], mean)
cal_of <- function(m, h, what) CAL[CAL$model == m & CAL$horizon == h, what]
Psel <- merge(P, pick, by = c("model", "K")); Psel <- Psel[sm_key(Psel) %in% full_key, ]
bins <- grep("^bin[0-9]+$", names(Psel), value = TRUE); B <- length(bins)
PIT <- aggregate(Psel[bins], Psel[c("model", "horizon")], sum)
pp  <- as.matrix(PIT[bins]) / rowSums(as.matrix(PIT[bins]))
PIT$D <- 100 * 0.5 * rowSums(abs(pp - 1 / B))
pit_D <- function(m, h) PIT$D[PIT$model == m & PIT$horizon == h]

# class-number sensitivity: each K against PeEn of the same K, station-months with every K
fa <- unique(Fi[, c("station", "month", "K")]); ca <- aggregate(K ~ station + month, fa, length)
allK_key <- sm_key(ca[ca$K == length(K_avail), ])
KD <- S[S$regime == "all" & S$model %in% c("Kernel", "Markov-best", "PeEn") & sm_key(S) %in% allK_key &
          S$station %in% ST, ]
km <- aggregate(model ~ station + month + K, KD, function(x) length(unique(x)))
km <- aggregate(K ~ station + month, km[km$model == 3, ], length)
KD <- KD[sm_key(KD) %in% sm_key(km[km$K == length(K_avail), ]), ]
KS <- metric_pool(KD, c("station", "K", "model", "horizon"))
ksens <- function(m, K, h) {
  a <- KS[KS$model == m & KS$K == K & KS$horizon == h, c("station", "crps")]
  b <- KS[KS$model == "PeEn" & KS$K == K & KS$horizon == h, c("station", "crps")]
  z <- merge(a, b, by = "station"); v <- 100 * (1 - z$crps.x / z$crps.y); c(skill = mean(v), won = sum(v > 0))
}
val_allK <- aggregate(val_ms_ratio ~ chosen + K, Fi[sm_key(Fi) %in% allK_key & Fi$chosen %in% c("Kernel", "Markov-best"), ], mean)

spearman <- sapply(HZ, function(h) if (NS >= 3) stats::cor(sskill("Kernel", "PeEn", h), dkmean, method = "spearman") else NA)
spearman_mb <- sapply(HZ, function(h) if (NS >= 3) stats::cor(sskill("Kernel", "Markov-best", h), dkmean, method = "spearman") else NA)
# lowest-index regime: station skill of the Kernel model in R4 against the share of R4 training windows of the station
reg_skill_st <- function(g, m, h) {
  a <- RS[RS$regime == g & RS$model == m & RS$horizon == h, c("station", "crps")]
  b <- RS[RS$regime == g & RS$model == "PeEn" & RS$horizon == h, c("station", "crps")]
  z <- merge(a, b, by = "station"); setNames(100 * (1 - z$crps.x / z$crps.y), z$station)
}
spearman_r4 <- sapply(HZ, function(h) { v <- reg_skill_st("4", "Kernel", h)
  if (length(v) >= 3) stats::cor(v, rshare[names(v), "4"], method = "spearman") else NA })

# ---------------------------------------- variant: Kernel model with the order-selected prior --
# From variant_dir only the Kernel model is taken, at the K chosen on its own validation scores, and
# renamed Kernel-osp. It is compared on the station-months of the main comparison that it also covers.
HAS_VAR <- !is.na(var_dir)
if (HAS_VAR) {
  RV <- read_results(var_dir)
  SV <- RV$scores; SV$regime <- as.character(SV$regime)
  K_v <- choose_K(RV$fits, "Kernel")$K
  # same data, origins and seeds: the references of the two runs must agree
  ck <- c("station", "month", "K", "regime", "model", "horizon")
  chk <- merge(S[S$model %in% c("PeEn", "Markov-1", "Markov-2", "Markov-3"), c(ck, "crps")],
               SV[SV$model %in% c("PeEn", "Markov-1", "Markov-2", "Markov-3"), c(ck, "crps")], by = ck)
  dev <- if (nrow(chk)) max(abs(chk$crps.x - chk$crps.y)) else NA
  if (!is.finite(dev) || dev > 1e-9)
    stop("variant_dir: PeEn and Markov scores differ from the main run (max |dCRPS| = ", dev, "); not the same data or settings")
  Vk <- SV[SV$model == "Kernel" & SV$K == K_v, ]; Vk$model <- VAR
  vh <- aggregate(horizon ~ station + month, Vk[Vk$regime == "all", ], function(x) length(unique(x)))
  vkey <- intersect(full_key, sm_key(vh[vh$horizon == length(HZ), ]))
  if (length(vkey) < length(full_key))
    message("Variant: ", length(full_key) - length(vkey), " station-month(s) of the main comparison missing; variant compared on ", length(vkey))
  SelV <- rbind(Sel[sm_key(Sel) %in% vkey, ], Vk[sm_key(Vk) %in% vkey, names(Sel)])
  StnV <- metric_pool(SelV[SelV$regime == "all", ], c("station", "model", "horizon"))
  vskill <- function(a, b, h) {
    x <- StnV[StnV$model == a & StnV$horizon == h, c("station", "crps")]
    y <- StnV[StnV$model == b & StnV$horizon == h, c("station", "crps")]
    z <- merge(x, y, by = "station"); setNames(100 * (1 - z$crps.x / z$crps.y), z$station)
  }
  VINF <- list()
  for (h in HZ) for (b in c("PeEn", "Kernel", "Markov-best")) VINF[[paste(b, h)]] <- infer(vskill(VAR, b, h))
  vinf <- function(b, h, what) VINF[[paste(b, h)]][[what]]
  RSV <- metric_pool(SelV[SelV$regime %in% as.character(1:4), ], c("station", "regime", "model", "horizon"))
  vreg <- function(g, a, b, h) {
    x <- RSV[RSV$regime == g & RSV$model == a & RSV$horizon == h, c("station", "crps")]
    y <- RSV[RSV$regime == g & RSV$model == b & RSV$horizon == h, c("station", "crps")]
    z <- merge(x, y, by = "station"); v <- 100 * (1 - z$crps.x / z$crps.y); c(skill = mean(v), won = sum(v > 0))
  }
  CalV <- merge(StnV[StnV$model == VAR, ], StnV[StnV$model == "PeEn", c("station", "horizon", "width80", "width95")],
                by = c("station", "horizon"), suffixes = c("", "_pe"))
  CalV$x80 <- CalV$coverage80_pct - T80; CalV$x95 <- CalV$coverage95_pct - T95
  CalV$rw80 <- 100 * (CalV$width80 / CalV$width80_pe - 1)
  CALV <- aggregate(CalV[c("x80", "x95", "rw80")], CalV["horizon"], mean)
  # order of the prior chain selected on validation, per station-month (fits: "prior=Markov-<order>")
  fv <- RV$fits[RV$fits$chosen == "Kernel" & RV$fits$K == K_v & sm_key(RV$fits) %in% vkey, ]
  prior_order <- table(factor(sub(".*prior=Markov-([0-9]+).*", "\\1", fv$settings), levels = c("1", "2", "3")))
  message(sprintf("Variant %s: K %d, %d station-months, prior order 1/2/3 in %s", var_dir, K_v, length(vkey),
                  paste(prior_order, collapse = "/")))
}

# ================================================================= TABLES ====
num  <- function(x, d) ifelse(is.finite(x), gsub("-", "$-$", formatC(x, format = "f", digits = d), fixed = TRUE), "--")
row_tex <- function(cells) paste0(paste(cells, collapse = " & "), " \\\\")
bf <- function(s) paste0("\\textbf{", s, "}")
MS <- meta_of(ST)

# Table 1: stations
tx <- c("\\begin{tabular}{@{}llcrrrcccrccrrrr@{}}", "\\toprule",
        paste0("Code & Station & K\\\"oppen & Lat. & Lon. & Elev. & Train & Val. & Test & Months & ",
               "$\\kmean$ & $\\dkmean$ & R1 & R2 & R3 & R4 \\\\"), "\\midrule")
for (i in seq_len(NS)) {
  s <- ST[i]
  tx <- c(tx, row_tex(c(s, MS$name[i], MS$kg[i], num(MS$lat[i], 2), num(MS$lon[i], 2),
                        ifelse(is.na(MS$elev[i]), "--", MS$elev[i]), MS$train[i], MS$val[i], MS$test[i],
                        n_months[[s]], num(kmean[s], 2), num(dkmean[s], 3),
                        sprintf("%.1f", 100 * rshare[s, as.character(1:4)]))))
}
writeLines(c(tx, "\\bottomrule", "\\end{tabular}"), file.path(tab_dir, "tab_stations.tex"))

# Table 2: absolute CRPS and nRMSE of every model at every lead time (benchmark values)
TM <- c("Persistence", "PeEn", "Markov-1", "Markov-best", "Kernel")
tx <- c(sprintf("\\begin{tabular}{@{}l%s@{}}", strrep("r", length(HZ))), "\\toprule",
        sprintf(" & \\multicolumn{%d}{c}{Lead time (min)} \\\\", length(HZ)),
        sprintf("\\cmidrule(l){2-%d}", length(HZ) + 1),
        row_tex(c("Model", HZ)), "\\midrule")
for (blk in list(list("CRPS ($\\times 10^{-2}$)", "crps", 100, 3), list("nRMSE (\\%)", "nrmse_pct", 1, 2))) {
  tx <- c(tx, sprintf("\\multicolumn{%d}{@{}l}{\\emph{%s}} \\\\", length(HZ) + 1, blk[[1]]))
  V <- sapply(HZ, function(h) sapply(TM, function(m) blk[[3]] * mean_of(m, h, blk[[2]])))
  for (i in seq_along(TM)) {
    cells <- num(V[i, ], blk[[4]])
    best <- abs(V[i, ] - apply(V, 2, min)) < 1e-12
    cells[best] <- bf(cells[best])
    tx <- c(tx, row_tex(c(TM[i], cells)))
  }
  if (blk[[2]] == "crps") tx <- c(tx, "\\addlinespace")
}
writeLines(c(tx, "\\bottomrule", "\\end{tabular}"), file.path(tab_dir, "tab_main.tex"))

# ================================================================ FIGURES ====
FONT <- 8                                                   # pt, every text in every figure
save_fig <- function(stem, w, h, draw) {
  pdf(file.path(fig_dir, paste0(stem, ".pdf")), width = w, height = h, pointsize = FONT,
      family = "Helvetica", useDingbats = FALSE)
  tryCatch(draw(), finally = dev.off())
  png(file.path(fig_dir, paste0(stem, ".png")), width = w, height = h, units = "in", res = 300,
      pointsize = FONT, type = if (isTRUE(capabilities("cairo"))) "cairo" else getOption("bitmapType"))
  tryCatch(draw(), finally = dev.off())
}
style <- function(mar) par(mar = mar, las = 1, bty = "l", tcl = -0.25, mgp = c(1.8, 0.4, 0), cex = 1,
                           cex.axis = 7 / FONT, lwd = 0.75, fg = "grey30", col.axis = "grey15")
shade <- function(col, a) adjustcolor(col, alpha.f = a)
zero  <- function() abline(h = 0, col = "grey40", lwd = 0.75)
tag   <- function(t, title = NULL) mtext(if (is.null(title)) bquote(bold(.(t))) else bquote(bold(.(t)) ~ .(title)),
                                         side = 3, line = 0.35, adj = 0, at = grconvertX(0, "nfc", "user"), cex = 1, xpd = NA)
ax_lead <- function() axis(1, at = HZ, labels = HZ, gap.axis = 0)
pts <- function(x, y, m, cex = 0.8) points(x, y, pch = PCH[[m]], bg = COL[[m]], col = "white", cex = cex, lwd = 0.5)

# ---- Fig. 1: station map (Robinson projection) ----
robinson <- function(lon, lat) {
  la <- seq(0, 90, by = 5)
  plen <- c(1.0000, 0.9986, 0.9954, 0.9900, 0.9822, 0.9730, 0.9600, 0.9427, 0.9216, 0.8962, 0.8679,
            0.8350, 0.7986, 0.7597, 0.7186, 0.6732, 0.6213, 0.5722, 0.5322)
  pdfe <- c(0.0000, 0.0620, 0.1240, 0.1860, 0.2480, 0.3100, 0.3720, 0.4340, 0.4958, 0.5571, 0.6176,
            0.6769, 0.7346, 0.7903, 0.8435, 0.8936, 0.9394, 0.9761, 1.0000)
  a <- abs(lat)
  cbind(x = 0.8487 * approx(la, plen, a, rule = 2)$y * lon * pi / 180, y = 1.3523 * sign(lat) * approx(la, pdfe, a, rule = 2)$y)
}
robinson_inv <- function(x, y) {                       # back to lon/lat; lon outside +-180 = outside the map outline
  la <- seq(0, 90, by = 5)
  plen <- c(1.0000, 0.9986, 0.9954, 0.9900, 0.9822, 0.9730, 0.9600, 0.9427, 0.9216, 0.8962, 0.8679,
            0.8350, 0.7986, 0.7597, 0.7186, 0.6732, 0.6213, 0.5722, 0.5322)
  pdfe <- c(0.0000, 0.0620, 0.1240, 0.1860, 0.2480, 0.3100, 0.3720, 0.4340, 0.4958, 0.5571, 0.6176,
            0.6769, 0.7346, 0.7903, 0.8435, 0.8936, 0.9394, 0.9761, 1.0000)
  v <- abs(y) / 1.3523; lat <- sign(y) * approx(pdfe, la, pmin(v, 1))$y; lat[v > 1] <- NA
  cbind(lon = x / (0.8487 * approx(la, plen, abs(lat))$y) * 180 / pi, lat = lat)
}
LPOS <- c(abs = 4, cab = 2, gob = 2, asp = 1, iza = 2, tam = 1, par = 4, run = 4, lrc = 4, flo = 4, pay = 2,
          xia = 2, sbo = 4, daa = 4, kwa = 3, syo = 3, tor = 3)
KGC  <- c(A = "#009E73", B = "#E69F00", C = "#56B4E9", D = "#0072B2", E = "#CC79A7")
KGN  <- c(A = "A tropical", B = "B arid", C = "C temperate", D = "D cold", E = "E polar")
fig1 <- function() {
  par(mar = c(0, 0, 0, 0), cex = 1, fg = "grey30", lwd = 0.75)
  plot(NA, xlim = c(-2.72, 2.72), ylim = c(-1.40, 1.40), asp = 1, axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
  ol <- rbind(robinson(rep(-180, 181), -90:90), robinson(rep(180, 181), 90:-90))
  polygon(ol[, 1], ol[, 2], col = "white", border = "grey60", lwd = 0.5)
  for (lt in c(-60, -30, 0, 30, 60)) { g <- robinson(-180:180, rep(lt, 361)); lines(g, col = "grey90", lwd = 0.4) }
  if (requireNamespace("maps", quietly = TRUE)) {
    w <- maps::map("world", fill = TRUE, plot = FALSE, wrap = c(-180, 180))   # polygons cut at the dateline
    p <- robinson(pmax(-180, pmin(180, w$x)), w$y)
    polygon(p[, 1], p[, 2], col = "grey88", border = "grey70", lwd = 0.25)
  }
  polygon(ol[, 1], ol[, 2], col = NA, border = "grey60", lwd = 0.5)            # outline on top of the land
  ok <- is.finite(MS$lat)
  ps <- robinson(MS$lon[ok], MS$lat[ok]); grp <- substr(MS$kg[ok], 1, 1)
  cc <- unname(KGC[grp]); cc[is.na(cc)] <- "grey70"
  points(ps[, 1], ps[, 2], pch = 21, bg = cc, col = "grey15", cex = 1.25, lwd = 0.6)
  pos <- LPOS[MS$code[ok]]; pos[is.na(pos)] <- 3
  text(ps[, 1], ps[, 2], MS$code[ok], pos = pos, offset = 0.55, cex = 1, font = 2, col = "grey10")
  used <- names(KGC)[names(KGC) %in% grp]
  lg_args <- list(bty = "n", title = "K\u00f6ppen-Geiger group", title.adj = 0, title.font = 2, legend = KGN[used], pch = 21,
                  pt.bg = KGC[used], col = "grey15", pt.cex = 1.1)
  # legend position: searched over the map so that the box lies inside the outline, keeps clear of every
  # station and its label, and covers as little land as possible (nearest to the South Pacific on ties)
  sz <- do.call(legend, c(list(x = 0, y = 0, plot = FALSE), lg_args))$rect
  cw <- par("cxy")[1]; ch <- par("cxy")[2]; off <- 0.55 * cw
  sw <- strwidth(MS$code[ok], font = 2); sh <- strheight("M") * 1.2
  lb <- cbind(x0 = ps[, 1] - cw / 2, x1 = ps[, 1] + cw / 2, y0 = ps[, 2] - ch / 2, y1 = ps[, 2] + ch / 2)   # marker
  tb <- cbind(x0 = ifelse(pos == 4, ps[, 1] + off, ifelse(pos == 2, ps[, 1] - off - sw, ps[, 1] - sw / 2)),
              x1 = ifelse(pos == 4, ps[, 1] + off + sw, ifelse(pos == 2, ps[, 1] - off, ps[, 1] + sw / 2)),
              y0 = ifelse(pos == 3, ps[, 2] + off, ifelse(pos == 1, ps[, 2] - off - sh, ps[, 2] - sh / 2)),
              y1 = ifelse(pos == 3, ps[, 2] + off + sh, ifelse(pos == 1, ps[, 2] - off, ps[, 2] + sh / 2)))
  keep_out <- rbind(lb, tb)
  gx <- seq(-2.7, 2.7 - sz$w, by = 0.04); gy <- seq(-1.33 + sz$h, 1.33, by = 0.04)
  cands <- expand.grid(x = gx, y = gy)
  m <- 0.05                                                                  # clearance (user units)
  clear <- vapply(seq_len(nrow(cands)), function(i) {
    x0 <- cands$x[i] - m; x1 <- cands$x[i] + sz$w + m; y1 <- cands$y[i] + m; y0 <- cands$y[i] - sz$h - m
    !any(keep_out[, "x0"] < x1 & keep_out[, "x1"] > x0 & keep_out[, "y0"] < y1 & keep_out[, "y1"] > y0)
  }, TRUE)
  ux <- seq(0, 1, length.out = 14); uy <- seq(0, 1, length.out = 8)
  frac <- function(i, what) {                                               # share of the box that is land / outside
    q <- expand.grid(u = ux, v = uy)
    ll <- robinson_inv(cands$x[i] + q$u * sz$w, cands$y[i] - q$v * sz$h)
    out <- !is.finite(ll[, 1]) | abs(ll[, 1]) > 178
    if (what == "out") return(mean(out))
    land <- !is.na(maps::map.where("world", ifelse(out, 0, ll[, 1]), ifelse(out, 0, ll[, 2])))
    mean(land & !out)
  }
  cs <- which(clear)
  cs <- cs[vapply(cs, frac, 0, what = "out") == 0]
  if (length(cs) && requireNamespace("maps", quietly = TRUE)) {
    lf <- vapply(cs, frac, 0, what = "land")
    pref <- robinson(-140, -38)                                              # South Pacific, open ocean
    d <- sqrt((cands$x[cs] + sz$w / 2 - pref[1])^2 + (cands$y[cs] - sz$h / 2 - pref[2])^2)
    b <- cs[order(lf, d)[1]]
    do.call(legend, c(list(x = cands$x[b], y = cands$y[b]), lg_args))
  } else {
    message("Map: no clear place for the legend inside the outline; drawn bottom left")
    do.call(legend, c(list(x = "bottomleft", inset = c(0.01, 0.02)), lg_args))
  }
}
save_fig("fig1_station_map", TEXTW, 3.25, fig1)

# ---- Fig. 2: skill against PeEn versus lead time ----
# (a) the Kernel model and its two components (prior alone = Markov-1, retrieval alone = Kernel-noprior);
# (b) the Kernel model against Markov-best and, if variant_dir is given, the Kernel model with the
#     order-selected prior (dashed). The band is the 95 % t-interval of the Kernel skill across stations.
LAB2 <- c(Kernel = "Kernel", `Markov-1` = "Prior alone (Markov-1)", `Kernel-noprior` = "Retrieval alone",
          `Markov-best` = "Markov-best", `Kernel-osp` = "Kernel, order-selected prior")
fig2 <- function() {
  par(mfrow = c(1, 2), oma = c(1.4, 0, 0, 0))
  lo <- sapply(HZ, function(h) inf("Kernel", "PeEn", h, "lo")); hi <- sapply(HZ, function(h) inf("Kernel", "PeEn", h, "hi"))
  panels <- list(c("Markov-1", if (HAS_NOPRIOR) "Kernel-noprior", "Kernel"),
                 c("Markov-best", if (HAS_VAR) VAR, "Kernel"))
  ttl <- c("Components of the Kernel model", "Choice of the prior")
  lpos <- c("bottomright", "bottom")
  for (k in 1:2) {
    ms <- panels[[k]]
    sk <- sapply(ms, function(m) sapply(HZ, function(h) if (m == VAR) vinf("PeEn", h, "mean") else inf(m, "PeEn", h, "mean")))
    yl <- range(c(sk, lo, hi, 0), na.rm = TRUE); yl <- yl + c(if (k == 1) -0.04 else -0.30, 0.06) * diff(yl)   # (b): room for the legend
    style(c(1.2, 2.9, 1.5, 0.6))
    plot(NA, xlim = range(HZ) + c(-0.3, 0.3), ylim = yl, xaxt = "n", xlab = "", ylab = "")
    ax_lead()
    if (all(is.finite(lo))) polygon(c(HZ, rev(HZ)), c(lo, rev(hi)), col = shade(COL[["Kernel"]], 0.15), border = NA)
    zero()
    for (m in ms) {
      if (m == VAR) {
        lines(HZ, sk[, m], col = COL[[m]], lwd = 1.1, lty = 2)
        points(HZ, sk[, m], pch = 21, bg = "white", col = COL[[m]], cex = 0.8, lwd = 0.8)
      } else { lines(HZ, sk[, m], col = COL[[m]], lwd = if (m == "Kernel") 1.6 else 1.1); pts(HZ, sk[, m], m) }
    }
    lg <- rev(ms)
    legend(lpos[k], legend = LAB2[lg], col = COL[lg], lty = ifelse(lg == VAR, 2, 1), lwd = ifelse(lg == "Kernel", 1.6, 1.1),
           pch = PCH[lg], pt.bg = ifelse(lg == VAR, "white", COL[lg]), pt.cex = 0.75, bty = "n", cex = 7 / FONT,
           seg.len = 2.2, inset = c(0.01, 0.01))
    mtext("CRPS skill vs PeEn (%)", side = 2, line = 2.0, las = 0)
    tag(sprintf("(%s)", letters[k]), ttl[k])
  }
  mtext("Lead time (min)", side = 1, outer = TRUE, line = 0.4)
}
save_fig("fig2_skill", TEXTW, 2.5, fig2)

# ---- Fig. 3: station x lead time skill, stations ordered by variability ----
DIV <- grDevices::colorRampPalette(c("#B3450A", "#E69F00", "#F6E3C4", "white", "#CFE3F3", "#56B4E9", "#0072B2"))(201)
fig3 <- function() {
  ordv <- ST[order(dkmean, decreasing = TRUE)]
  A <- sapply(HZ, function(h) sskill("Kernel", "PeEn", h)[ordv])
  Bm <- sapply(HZ, function(h) sskill("Kernel", "Markov-best", h)[ordv])
  A <- matrix(A, nrow = length(ordv)); Bm <- matrix(Bm, nrow = length(ordv))
  L <- max(5, ceiling(max(abs(c(A, Bm)), na.rm = TRUE) / 5) * 5)
  n <- length(ordv); nh <- length(HZ)
  lab <- sprintf("%s  %.3f", meta_of(ordv)$plain, dkmean[ordv])
  par(mfrow = c(1, 2), oma = c(0, 8.6, 0.2, 0), cex = 1)
  extra <- 2                                                        # summary rows: Spearman rho and stations won
  for (k in 1:2) {
    M <- if (k == 1) A else Bm
    rho <- if (k == 1) spearman else spearman_mb
    par(mar = c(1.6, 0.3, 1.6, 0.6), xaxs = "i", yaxs = "i", fg = "grey30", tcl = -0.2, mgp = c(1.4, 0.3, 0), xpd = FALSE)
    plot(NA, xlim = c(0.5, nh + 0.5), ylim = c(0.5, n + extra + 0.5), axes = FALSE, xlab = "", ylab = "")
    for (i in seq_len(n)) for (j in seq_len(nh)) {
      v <- M[i, j]; y <- n - i + 1 + extra
      cl <- if (is.finite(v)) DIV[round(100 * max(-1, min(1, v / L))) + 101] else "grey95"
      rect(j - 0.5, y - 0.5, j + 0.5, y + 0.5, col = cl, border = "white", lwd = 0.6)
      if (is.finite(v)) text(j, y, sprintf("%.1f", v), cex = 6.2 / FONT, col = if (abs(v) > 0.62 * L) "white" else "grey10")
    }
    wn <- colSums(M > 0, na.rm = TRUE)
    text(seq_len(nh), 2, ifelse(is.finite(rho), sprintf("%.2f", rho), "--"), cex = 6.2 / FONT, col = "grey20")
    text(seq_len(nh), 1, sprintf("%d/%d", wn, n), cex = 6.2 / FONT, col = "grey20")
    if (k == 1) {                                                   # row labels, shared by both panels
      par(xpd = NA)
      mtext(lab, side = 2, at = (n:1) + extra, las = 1, line = 0.3, cex = 7 / FONT, col = "grey10")
      mtext(expression(bold("Spearman " * rho)), side = 2, at = 2, las = 1, line = 0.3, cex = 7 / FONT, col = "grey10")
      mtext(expression(bold("Stations won")), side = 2, at = 1, las = 1, line = 0.3, cex = 7 / FONT, col = "grey10")
      mtext(expression(bold("Station") ~~~ bold(bar("|" * Delta * k[c] * "|"))), side = 3, line = -0.35, at = 0.4,
            adj = 1, cex = 7 / FONT, col = "grey10")
      par(xpd = FALSE)
    }
    abline(h = extra + 0.5, col = "grey40", lwd = 0.6)
    axis(1, at = seq_len(nh), labels = HZ, lwd = 0, lwd.ticks = 0, cex.axis = 7 / FONT, line = -0.6)
    mtext("Lead time (min)", side = 1, line = 0.8, cex = 7 / FONT)
    mtext(bquote(bold(.(c("(a)", "(b)")[k])) ~ .(c("Kernel vs PeEn", "Kernel vs Markov-best")[k])),
          side = 3, line = 0.55, adj = 0, cex = 1)
  }
}
save_fig("fig3_stations", TEXTW, 0.95 + 0.17 * (NS + 2), fig3)

# ---- Fig. 4: skill against same-regime PeEn, one panel per regime; second row: R4 by station ----
# (e), (f): Kernel skill in R4 at each station against the share of R4 in the station's training windows,
# at the lead times R4_H, coloured by Koppen-Geiger group as in Fig. 1, with the Spearman correlation.
place_labels <- function(x, y, lab) {                       # right, left, above or below each point, no overlap
  w <- strwidth(lab, cex = 6.5 / FONT); h <- strheight("M", cex = 6.5 / FONT) * 1.25
  dx <- 0.8 * strwidth("M"); dy <- 1.05 * h
  pw <- 0.45 * strwidth("M"); ph <- 0.45 * strheight("M")       # half size of a point marker
  pts_box <- cbind(x - pw, x + pw, y - ph, y + ph); lab_box <- matrix(numeric(0), 0, 4)
  hit <- function(B, b) nrow(B) > 0 && any(B[, 1] < b[2] & B[, 2] > b[1] & B[, 3] < b[4] & B[, 4] > b[3])
  usr <- par("usr"); out <- matrix(NA, length(x), 2)
  for (i in order(x)) {
    cand <- rbind(c(x[i] + dx, y[i]), c(x[i] - dx - w[i], y[i]), c(x[i] - w[i] / 2, y[i] + dy), c(x[i] - w[i] / 2, y[i] - dy),
                  c(x[i] + 0.6 * dx, y[i] + dy), c(x[i] + 0.6 * dx, y[i] - dy), c(x[i] - 0.6 * dx - w[i], y[i] + dy),
                  c(x[i] - 0.6 * dx - w[i], y[i] - dy))
    box <- function(c0) c(c0[1], c0[1] + w[i], c0[2] - h / 2, c0[2] + h / 2)
    ok <- apply(cand, 1, function(c0) { b <- box(c0)
      b[1] > usr[1] && b[2] < usr[2] && b[3] > usr[3] && b[4] < usr[4] && !hit(pts_box[-i, , drop = FALSE], b) && !hit(lab_box, b) })
    if (!any(ok)) message("Label ", lab[i], ": no free place; drawn to the right")
    j <- if (any(ok)) which(ok)[1] else 1L
    out[i, ] <- cand[j, ]; lab_box <- rbind(lab_box, box(cand[j, ]))
  }
  text(out[, 1], out[, 2], lab, adj = c(0, 0.5), cex = 6.5 / FONT, col = "grey15")
}
fig4 <- function() {
  layout(matrix(c(1, 2, 3, 4, 5, 5, 6, 6), 2, byrow = TRUE), heights = c(1, 1.1))
  par(oma = c(0, 2.6, 0.2, 0.2))
  yl <- range(c(REG$skill, 0), na.rm = TRUE); yl <- yl + c(-0.05, 0.08) * diff(yl)
  gl <- c("R1 (clearest)", "R2", "R3", "R4 (lowest index)")
  for (g in 1:4) {
    style(c(2.4, if (g == 1) 0.6 else 0.4, 1.6, 0.3))
    plot(NA, xlim = range(HZ) + c(-0.3, 0.3), ylim = yl, xaxt = "n", yaxt = "n", xlab = "", ylab = "")
    ax_lead(); axis(2, labels = g == 1); zero()
    for (m in c("Markov-best", "Kernel")) {
      z <- REG[REG$regime == g & REG$model == m, ]
      lines(z$horizon, z$skill, col = COL[[m]], lwd = if (m == "Kernel") 1.5 else 1.1); pts(z$horizon, z$skill, m, 0.7)
    }
    mtext(bquote(bold(.(sprintf("(%s)", letters[g]))) ~ bold(.(gl[g]))), side = 3, line = 0.55, adj = 0, cex = 1)
    mtext(sprintf("%.0f%% of test origins", reg_share[g]), side = 3, line = -0.15, adj = 0, cex = 6.5 / FONT, col = "grey35")
    mtext("Lead time (min)", side = 1, line = 1.3, cex = 7 / FONT)
    if (g == 1) {
      legend("bottomleft", legend = c("Kernel", "Markov-best"), col = COL[c("Kernel", "Markov-best")],
             pch = PCH[c("Kernel", "Markov-best")], pt.bg = COL[c("Kernel", "Markov-best")],
             lwd = c(1.5, 1.1), bty = "n", cex = 7 / FONT, pt.cex = 0.7, seg.len = 1.6)
      par(xpd = NA); mtext("Skill vs same-regime PeEn (%)", side = 2, line = 2.0, las = 0); par(xpd = FALSE)
    }
  }
  sh <- 100 * rshare[, "4"]
  vv <- lapply(R4_H, function(h) reg_skill_st("4", "Kernel", h))
  yr <- range(c(unlist(vv), 0), na.rm = TRUE); yr <- yr + c(-0.06, 0.10) * diff(yr)
  for (k in seq_along(R4_H)) {
    v <- vv[[k]]; x <- sh[names(v)]
    style(c(2.4, if (k == 1) 0.6 else 2.0, 1.6, 0.6))
    plot(NA, xlim = c(0, 5 * ceiling(1.12 * max(x) / 5)), ylim = yr, xlab = "", ylab = "", yaxt = "n")   # room for labels
    axis(2, labels = k == 1); zero()
    grp <- substr(meta_of(names(v))$kg, 1, 1); cc <- unname(KGC[grp]); cc[is.na(cc)] <- "grey70"
    points(x, v, pch = 21, bg = cc, col = "grey15", cex = 1.0, lwd = 0.5)
    place_labels(x, v, names(v))
    rho <- spearman_r4[match(R4_H[k], HZ)]
    text(par("usr")[2] - 0.02 * diff(par("usr")[1:2]), par("usr")[3] + 0.06 * diff(par("usr")[3:4]),
         bquote("Spearman" ~ rho == .(sprintf("%.2f", rho))), adj = c(1, 0), cex = 7 / FONT, col = "grey15")
    mtext(bquote(bold(.(sprintf("(%s)", letters[4 + k]))) ~ bold(.(sprintf("R4 by station, %d min", R4_H[k])))),
          side = 3, line = 0.55, adj = 0, cex = 1)
    mtext("Share of R4 in the training windows (%)", side = 1, line = 1.3, cex = 7 / FONT)
    if (k == 1) { par(xpd = NA); mtext("R4 skill vs PeEn (%)", side = 2, line = 2.0, las = 0); par(xpd = FALSE) }
  }
}
save_fig("fig4_regimes", TEXTW, 4.4, fig4)

# ---- Fig. 5: reliability versus lead time (interval widths are reported in the text) ----
fig5 <- function() {
  par(mfrow = c(1, 2), oma = c(1.6, 0, 1.6, 0.2))
  what <- c("x80", "x95"); ttl <- c("80% interval: coverage minus target", "95% interval: coverage minus target")
  allv <- sapply(what, function(w) sapply(ENS, function(m) sapply(HZ, function(h) cal_of(m, h, w))))
  ymax <- max(CAL_YLIM, ceiling(max(abs(allv), na.rm = TRUE)))
  if (ymax > CAL_YLIM) message("Fig. 5: coverage departures reach ", ymax, " points; y axis widened to +-", ymax)
  for (i in 1:2) {
    style(c(1.0, 2.7, 1.5, 0.6))
    V <- matrix(sapply(ENS, function(m) sapply(HZ, function(h) cal_of(m, h, what[i]))), nrow = length(HZ), dimnames = list(NULL, ENS))
    plot(NA, xlim = range(HZ) + c(-0.3, 0.3), ylim = c(-ymax, ymax) * 1.04, xaxt = "n", yaxt = "n", xlab = "", ylab = "")
    ax_lead(); axis(2, at = seq(-ymax, ymax, length.out = 5)); zero()
    for (m in rev(ENS)) { lines(HZ, V[, m], col = COL[[m]], lwd = if (m == "Kernel") 1.5 else 1.1); pts(HZ, V[, m], m, 0.7) }
    mtext("Percentage points", side = 2, line = 1.8, las = 0, cex = 7 / FONT)
    tag(sprintf("(%s)", letters[i]), ttl[i])
  }
  mtext("Lead time (min)", side = 1, outer = TRUE, line = 0.5)
  op <- par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE); on.exit(par(op))
  plot.new()
  legend("top", horiz = TRUE, legend = ENS, col = COL[ENS], pch = PCH[ENS], pt.bg = COL[ENS], lwd = c(1.5, 1.1, 1.1),
         bty = "n", cex = 7 / FONT, pt.cex = 0.7, seg.len = 1.6, x.intersp = 0.6, text.width = c(0.07, 0.1, 0.07))
}
save_fig("fig5_calibration", TEXTW, 2.2, fig5)

# ---- Fig. 6: example - how the forecast follows the recent trajectory ----
# Selection rules use observations only (never a score) and aim at typical, not extreme, situations.
# Over all test origins of EX_STATION (months with saved models):
#   A steady sky   : R1 origin whose observed range over the next 10 min is at the median of R1 origins
#   B ramp onset   : calm history (24-min SD below the median of all origins) followed by a drop over
#                    the next EX_H min at the EX_QB quantile of the drops of all origins
#   C broken cloud : R2 or R3 origin whose 24-min history SD is at the median of R2 and R3 origins
#   Each origin gets the distance |percentile - target| for each situation (Inf when not eligible).
# Window: EX_SPAN consecutive test origins, all within EX_NOON h of local solar noon (UTC + longitude/15,
#   mean solar time) and with every observation of the figure (EX_PAST min of history to 10 min ahead)
#   inside the central EX_CORE of the station's test values, and a share of R1 origins within EX_R1;
#   among these windows, the one whose A, B and
#   C (at least EX_GAP min apart, at most EX_SPREAD min from first to last) have the smallest summed
#   distance; the window drawn is then the valid one centred on A, B and C. If no window passes the
#   noon or range rule, that rule is dropped with a message.
example <- function() {
  if (is.na(proj_dir) || !file.exists(file.path(proj_dir, "src", "solar.cpp"))) stop("project_dir (fourth argument) not given or not a project folder")
  if (is.null(cfg)) stop("config_resolved.yml not found in results_dir (or package yaml missing)")
  for (p in c("Rcpp", "yaml")) if (!requireNamespace(p, quietly = TRUE)) stop("package ", p, " is required")
  px <- new.env(parent = globalenv())
  for (f in c("data", "models", "sampler", "score", "experiment", "predict"))
    sys.source(file.path(proj_dir, "R", paste0(f, ".R")), envir = px)
  Rcpp::sourceCpp(file.path(proj_dir, "src", "solar.cpp"), cacheDir = file.path(proj_dir, ".cpp_cache"), env = px)
  c2 <- cfg; if (!dir.exists(c2$data_dir)) c2$data_dir <- file.path(proj_dir, c2$data_dir)
  job <- function(st, mo) file.path(res_dir, "jobs", st, sprintf("K%d_m%02d.rds", K_k, mo))
  mo_of <- function(st) { m <- sort(unique(as.integer(Sel$month[Sel$station == st]))); m[file.exists(job(st, m))] }
  st <- if (EX_STATION %in% ST && length(mo_of(EX_STATION))) EX_STATION else {
    c3 <- ST[vapply(ST, function(s) length(mo_of(s)) > 0, TRUE)]
    if (!length(c3)) stop("no saved monthly models"); c3[which.max(dkmean[c3])] }
  months <- mo_of(st)
  options(solar_tag = paste("example", st))
  df <- px$load_station(c2, st)
  L <- c2$lmax; H <- c2$horizon; n <- nrow(df)
  reg <- readRDS(job(st, months[1]))$model$regimes
  ok <- which(seq_len(n) >= L); ok <- ok[df$seg[ok - L + 1L] == df$seg[ok]]
  df$regime <- NA_integer_; df$regime[ok] <- px$regime_assign(df$kc, ok, L, reg$centre, reg$spread, reg$centres)
  fwd <- logical(n); k <- seq_len(n - H); fwd[k] <- df$seg[k + H] == df$seg[k]
  cand <- which(!is.na(df$regime) & fwd & df$split == "test" & df$month %in% months & seq_len(n) > L)
  if (length(cand) < EX_SPAN) stop("too few test origins at ", st)
  # observed descriptors of every test origin
  obs <- function(off) matrix(df$kc[as.vector(outer(cand, off, "+"))], length(cand))
  Fu <- obs(seq_len(H)); Pa <- obs((-L + 1L):0); Ob <- obs(-EX_PAST:H)
  fmin <- do.call(pmin, as.data.frame(Fu)); fmax <- do.call(pmax, as.data.frame(Fu))
  frange <- fmax - fmin; drop <- df$kc[cand] - do.call(pmin, as.data.frame(Fu[, seq_len(EX_H), drop = FALSE]))
  hsd <- sqrt(rowSums((Pa - rowMeans(Pa))^2) / (L - 1))
  rg <- df$regime[cand]; r1 <- rg == 1; rv <- rg %in% 2:3; calm <- hsd <= stats::median(hsd)
  if (!any(r1) || !any(rv)) stop("no R1 or no R2/R3 test origins at ", st)
  pct <- function(x, ref) stats::ecdf(ref)(x)
  dA <- ifelse(r1, abs(pct(frange, frange[r1]) - 0.5), Inf)
  dB <- ifelse(calm, abs(pct(drop, drop) - EX_QB), Inf)
  dC <- ifelse(rv, abs(pct(hsd, hsd[rv]) - 0.5), Inf)
  # windows of EX_SPAN consecutive origins (same segment, no gap) that pass the rules
  tv <- df$kc[df$split == "test" & df$month %in% months & is.finite(df$kc)]
  lim <- stats::quantile(tv, c(1 - EX_CORE, 1 + EX_CORE) / 2, names = FALSE)
  inside <- rowSums(Ob < lim[1] | Ob > lim[2]) == 0
  solar_h <- ((as.numeric(df$time[cand]) / 3600 + meta_of(st)$lon / 15) %% 24)   # mean solar time (h)
  high <- abs(solar_h - 12) <= EX_NOON
  starts <- function(good, mix = TRUE) {
    s <- seq_len(length(cand) - EX_SPAN + 1L)
    s <- s[cand[s + EX_SPAN - 1L] - cand[s] == EX_SPAN - 1L]
    stopifnot(length(good) == length(cand))
    bad <- cumsum(c(0, !good)); s <- s[bad[s + EX_SPAN] - bad[s] == 0]
    if (mix) { c1 <- cumsum(c(0, r1)); sh <- (c1[s + EX_SPAN] - c1[s]) / EX_SPAN; s <- s[sh >= EX_R1[1] & sh <= EX_R1[2]] }
    s
  }
  s <- starts(inside & high)
  if (!length(s)) { s <- starts(inside & high, FALSE); message("Example: no window with an R1 share in [", EX_R1[1], ", ", EX_R1[2], "]; share rule dropped") }
  if (!length(s)) { s <- starts(inside); message("Example: no window within ", EX_NOON, " h of solar noon; noon rule dropped") }
  if (!length(s)) { s <- starts(rep(TRUE, length(cand))); message("Example: no window inside the central range; range rule dropped") }
  if (!length(s)) stop("no window of ", EX_SPAN, " consecutive origins at ", st)
  wmin <- function(d) { m <- rep(Inf, length(s)); for (o in 0:(EX_SPAN - 1L)) m <- pmin(m, d[s + o]); m }
  rough <- wmin(dA) + wmin(dB) + wmin(dC)
  pick <- function(j) {                                  # best A, B, C inside the window, EX_GAP apart
    q <- j + 0:(EX_SPAN - 1L)
    top <- function(d) { o <- q[order(d[q])][seq_len(40L)]; o[is.finite(d[o])] }
    a <- top(dA); b <- top(dB); c3 <- top(dC)
    if (!length(a) || !length(b) || !length(c3)) return(c(Inf, NA, NA, NA))
    far <- function(x, y) abs(outer(cand[x], cand[y], "-")) >= EX_GAP
    v <- outer(outer(dA[a], dB[b], "+"), dC[c3], "+")       # summed distance of every (A, B, C)
    t3 <- array(cand[a], dim(v)); t3b <- aperm(array(cand[b], dim(v)[c(2, 1, 3)]), c(2, 1, 3))
    t3c <- aperm(array(cand[c3], dim(v)[c(3, 1, 2)]), c(2, 3, 1))
    spread <- pmax(t3, t3b, t3c) - pmin(t3, t3b, t3c)
    v[!(array(far(a, b), dim(v)) & aperm(array(far(c3, a), dim(v)[c(3, 1, 2)]), c(2, 3, 1)) &
        aperm(array(far(c3, b), dim(v)[c(3, 2, 1)]), c(3, 2, 1))) | spread > EX_SPREAD] <- Inf
    k <- which.min(v); if (!length(k) || !is.finite(v[k])) return(c(Inf, NA, NA, NA))
    ix <- arrayInd(k, dim(v)); c(v[k], a[ix[1]], b[ix[2]], c3[ix[3]])
  }
  sel <- s[order(rough)[seq_len(min(200L, length(s)))]]
  res <- t(vapply(sel, pick, numeric(4)))
  b <- which.min(res[, 1]); if (!is.finite(res[b, 1])) stop("no window holds A, B and C ", EX_GAP, " min apart")
  A <- cand[res[b, 2]]; Bo <- cand[res[b, 3]]; C <- cand[res[b, 4]]
  t3 <- c(A, Bo, C); hold <- s[cand[s] <= min(t3) & cand[s] + EX_SPAN - 1L >= max(t3)]   # valid windows holding all three
  w <- cand[hold[which.min(abs(cand[hold] + (EX_SPAN - 1) / 2 - mean(range(t3))))] + 0:(EX_SPAN - 1L)]
  message(sprintf("Example %s: A %s (range pct %.2f), B %s (drop pct %.2f), C %s (history-SD pct %.2f)", st,
                  format(df$time[A], "%Y-%m-%d %H:%M"), pct(frange[res[b, 2]], frange[r1]),
                  format(df$time[Bo], "%H:%M"), pct(drop[res[b, 3]], drop),
                  format(df$time[C], "%H:%M"), pct(hsd[res[b, 4]], hsd[rv])))
  mo <- df$month[w[1]]
  mod <- readRDS(job(st, mo))$model
  seedK <- c2$seed + 100L * mo + K_k; seedP <- c2$seed + 100L * mo
  hist_of <- function(i) df$kc[(i - L + 1L):i]
  qs <- function(x) stats::quantile(x, c(0.1, 0.5, 0.9), names = FALSE)
  band <- t(sapply(w, function(i) c(qs(px$forecast_paths(mod, hist_of(i), c2$n_samples, EX_H, seedK, "Kernel")[, EX_H]),
                                    qs(px$forecast_paths(mod, hist_of(i), c2$n_samples, EX_H, seedP, "PeEn")[, EX_H]))))
  fair <- function(x, y) { s <- length(x); mean(abs(x - y)) - sum((2 * seq_len(s) - s - 1) * sort(x)) / (s * (s - 1)) }
  fans <- lapply(c(A = A, B = Bo, C = C), function(i) {
    XK <- px$forecast_paths(mod, hist_of(i), c2$n_samples, H, seedK, "Kernel")
    XP <- px$forecast_paths(mod, hist_of(i), c2$n_samples, H, seedP, "PeEn")
    y <- df$kc[i + seq_len(H)]
    list(i = i, XK = XK, XP = XP, y = y, past = df$kc[(i - EX_PAST):i], regime = df$regime[i],
         crpsK = mean(sapply(seq_len(H), function(h) fair(XK[, h], y[h]))),
         crpsP = mean(sapply(seq_len(H), function(h) fair(XP[, h], y[h]))))
  })
  list(station = st, df = df, w = w, band = band, fans = fans, H = H, day = format(df$time[w[1]], "%Y-%m-%d"))
}
EX <- tryCatch(example(), error = function(e) { message("Example figure skipped: ", conditionMessage(e)); NULL })

hhmm <- function(t) format(t, "%H:%M", tz = "UTC")
if (!is.null(EX)) {
  fig6 <- function() {
    layout(matrix(c(1, 1, 1, 2, 3, 4), 2, byrow = TRUE), heights = c(1.1, 1))
    par(oma = c(1.7, 0, 0, 0))
    df <- EX$df; w <- EX$w
    t0 <- floor(as.numeric(df$time[w[1]]) / 86400) * 86400              # midnight UTC of the window's day
    hx <- function(i) (as.numeric(df$time[i]) - t0) / 3600               # hours since then (may pass 24)
    to <- hx(w); tt <- to + EX_H / 60                                    # origin and target times
    style(c(2.2, 2.9, 1.5, 0.6))
    xl <- range(c(to, tt)); plot(NA, xlim = xl, ylim = c(0, 1.5), xaxt = "n", xlab = "", ylab = "", xaxs = "i")
    at <- pretty(xl * 60, n = 6) / 60; at <- at[at >= xl[1] & at <= xl[2]]
    axis(1, at = at, labels = sprintf("%02d:%02d", floor(at) %% 24, round(60 * (at %% 1))))
    polygon(c(tt, rev(tt)), c(EX$band[, 1], rev(EX$band[, 3])), col = shade(COL[["Kernel"]], 0.25), border = NA)
    lines(tt, EX$band[, 1], col = COL[["Kernel"]], lwd = 0.6); lines(tt, EX$band[, 3], col = COL[["Kernel"]], lwd = 0.6)
    lines(tt, EX$band[, 2], col = MEDC, lwd = 1.2)
    lines(tt, EX$band[, 4], col = "grey15", lty = 2, lwd = 0.7); lines(tt, EX$band[, 6], col = "grey15", lty = 2, lwd = 0.7)
    ob <- c(w, max(w) + seq_len(EX_H)); lines(hx(ob), df$kc[ob], col = "black", lwd = 0.9)
    for (k in names(EX$fans)) {
      x0 <- hx(EX$fans[[k]]$i)
      abline(v = x0, col = "grey45", lty = 3, lwd = 0.7)
      text(x0, 1.5, k, adj = c(0.5, 1.4), font = 2)
    }
    mtext("Clear-sky index", side = 2, line = 2.0, las = 0)
    mtext("Time (UTC)", side = 1, line = 1.4, cex = 7 / FONT)
    dd <- as.Date(EX$day)
    tag("(a)", sprintf("%s, %d %s %s: %d-min-ahead forecasts", meta_of(EX$station)$plain, as.integer(format(dd, "%d")),
                       month.name[as.integer(format(dd, "%m"))], format(dd, "%Y"), EX_H))
    labs <- c(A = "steady sky (R1)", B = "ramp onset", C = "broken cloud")
    for (k in seq_along(EX$fans)) {
      f <- EX$fans[[k]]; nm <- names(EX$fans)[k]
      style(c(2.4, if (k == 1) 2.9 else 0.8, 2.3, 0.6))
      plot(NA, xlim = c(-EX_PAST, EX$H), ylim = c(0, 1.5), xlab = "", ylab = "", yaxt = "n", xaxs = "i")
      axis(2, labels = k == 1)
      sh <- round(seq(1, nrow(f$XK), length.out = min(EX_SHOW, nrow(f$XK))))
      for (s in sh) lines(0:EX$H, c(f$past[EX_PAST + 1], f$XK[s, ]), col = shade(COL[["Kernel"]], 0.12), lwd = 0.5)
      qk <- apply(f$XK, 2, stats::quantile, c(0.1, 0.5, 0.9)); qp <- apply(f$XP, 2, stats::quantile, c(0.1, 0.9))
      polygon(c(1:EX$H, EX$H:1), c(qk[1, ], rev(qk[3, ])), col = shade(COL[["Kernel"]], 0.25), border = NA)
      for (r in c(1, 3)) lines(1:EX$H, qk[r, ], col = COL[["Kernel"]], lwd = 0.6)
      for (r in 1:2) lines(1:EX$H, qp[r, ], col = "grey15", lty = 2, lwd = 0.8)
      lines(1:EX$H, qk[2, ], col = MEDC, lwd = 1.2)
      lines(-EX_PAST:0, f$past, col = "black", lwd = 0.9)
      lines(0:EX$H, c(f$past[EX_PAST + 1], f$y), col = "black", lwd = 0.9)
      points(1:EX$H, f$y, pch = 16, cex = 0.35)
      abline(v = 0, col = "grey45", lty = 3, lwd = 0.7)
      if (k == 1) mtext("Clear-sky index", side = 2, line = 2.0, las = 0)
      mtext("Minutes from origin", side = 1, line = 1.4, cex = 7 / FONT)
      mtext(bquote(bold(.(sprintf("(%s)", letters[k + 1]))) ~ .(sprintf("%s: %s, %s UTC", nm, labs[nm], hhmm(EX$df$time[f$i])))),
            side = 3, line = 0.9, adj = 0, at = grconvertX(0, "nfc", "user"), cex = 1, xpd = NA)
      mtext(sprintf("CRPS (1-10 min): Kernel %.3f, PeEn %.3f", f$crpsK, f$crpsP), side = 3, line = 0.05,
            adj = 0, at = grconvertX(0, "nfc", "user"), cex = 6.5 / FONT, col = "grey30")
    }
    op <- par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE); on.exit(par(op))
    plot.new()
    labs6 <- c("Observed", "Kernel paths", "Kernel 80% interval", "Kernel median", "PeEn 80% interval")
    legend("bottom", horiz = TRUE, bty = "n", cex = 7 / FONT, seg.len = 1.6, inset = 0.005, x.intersp = 0.5,
           text.width = strwidth(labs6, cex = 7 / FONT) + 0.035, legend = labs6,
           col = c("black", shade(COL[["Kernel"]], 0.5), COL[["Kernel"]], MEDC, "grey15"), lty = c(1, 1, NA, 1, 2),
           lwd = c(0.9, 0.8, 0.6, 1.2, 0.8), pch = c(NA, NA, 22, NA, NA), pt.bg = c(NA, NA, shade(COL[["Kernel"]], 0.25), NA, NA),
           pt.cex = 1.9, pt.lwd = 0.6)
  }
  save_fig("fig6_example", TEXTW, 4.4, fig6)
}

# ============================================================ LaTeX MACROS ===
MAC <- character(0)
put <- function(key, val) MAC[[key]] <<- val
sg  <- function(x, d = 2) if (!is.finite(x)) "\\textbf{n/a}" else
  paste0("\\ensuremath{", if (round(x, d) < 0) "-" else "+", "}", formatC(abs(x), format = "f", digits = d))
nm_ <- function(x, d = 2) if (!is.finite(x)) "\\textbf{n/a}" else
  paste0(if (round(x, d) < 0) "\\ensuremath{-}" else "", formatC(abs(x), format = "f", digits = d))
it_ <- function(x) if (!is.finite(x)) "\\textbf{n/a}" else as.character(as.integer(x))
pv  <- function(p) if (!is.finite(p)) "\\textbf{n/a}" else if (p < 0.001) "\\ensuremath{<}0.001" else formatC(p, format = "f", digits = 3)
prel <- function(p) if (!is.finite(p)) "\\textbf{n/a}" else if (p < 0.001) "\\ensuremath{p<0.001}" else paste0("\\ensuremath{p=", formatC(p, format = "f", digits = 3), "}")   # p with its relation

put("n-stations", it_(NS)); put("n-station-months", it_(NSM))
put("n-station-months-possible", it_(NS * N_MONTHS_CFG)); put("n-origins", gsub(",", "{,}", format(N_ORIG, big.mark = ","), fixed = TRUE))
put("K-kernel", it_(K_k)); put("K-markovbest", it_(K_m)); put("K-grid", paste(K_cand, collapse = ", "))
put("n-paths", it_(M_ENS)); put("target80", nm_(T80)); put("target95", nm_(T95))
for (m in setdiff(MODS_PRESENT, "PeEn")) {
  mk <- MKEY[[m]]; v <- sapply(HZ, function(h) inf(m, "PeEn", h, "mean"))
  put(paste0("skillmin-", mk), sg(min(v))); put(paste0("skillmax-", mk), sg(max(v)))
  put(paste0("skillmax-at-", mk), it_(HZ[which.max(v)]))
  for (h in HZ) {
    put(sprintf("skill-%s-%d", mk, h), sg(inf(m, "PeEn", h, "mean")))
    put(sprintf("won-%s-%d", mk, h), it_(inf(m, "PeEn", h, "won")))
    put(sprintf("cilo-%s-%d", mk, h), sg(inf(m, "PeEn", h, "lo"))); put(sprintf("cihi-%s-%d", mk, h), sg(inf(m, "PeEn", h, "hi")))
    put(sprintf("p-%s-%d", mk, h), pv(inf(m, "PeEn", h, "p")))
    put(sprintf("prel-%s-%d", mk, h), prel(inf(m, "PeEn", h, "p")))
  }
}
for (h in HZ) {
  put(sprintf("skill-kvm-%d", h), sg(inf("Kernel", "Markov-best", h, "mean")))
  put(sprintf("won-kvm-%d", h), it_(inf("Kernel", "Markov-best", h, "won")))
  put(sprintf("cilo-kvm-%d", h), sg(inf("Kernel", "Markov-best", h, "lo"))); put(sprintf("cihi-kvm-%d", h), sg(inf("Kernel", "Markov-best", h, "hi")))
  put(sprintf("p-kvm-%d", h), pv(inf("Kernel", "Markov-best", h, "p")))
  put(sprintf("prel-kvm-%d", h), prel(inf("Kernel", "Markov-best", h, "p")))
  for (m in TM) {
    put(sprintf("crps-%s-%d", MKEY[[m]], h), nm_(mean_of(m, h, "crps"), 4))
    put(sprintf("nrmse-%s-%d", MKEY[[m]], h), nm_(mean_of(m, h, "nrmse_pct")))
  }
  put(sprintf("spearman-%d", h), nm_(spearman[match(h, HZ)]))
  put(sprintf("spearmanmb-%d", h), nm_(spearman_mb[match(h, HZ)]))
  put(sprintf("spearman-r4-%d", h), nm_(spearman_r4[match(h, HZ)]))
  for (m in ENS) {
    put(sprintf("cov80-%s-%d", MKEY[[m]], h), sg(cal_of(m, h, "x80"))); put(sprintf("cov95-%s-%d", MKEY[[m]], h), sg(cal_of(m, h, "x95")))
    put(sprintf("pitD-%s-%d", MKEY[[m]], h), nm_(pit_D(m, h), 1))
    if (m != "PeEn") { put(sprintf("width80-%s-%d", MKEY[[m]], h), sg(cal_of(m, h, "rw80"), 1))
                       put(sprintf("width95-%s-%d", MKEY[[m]], h), sg(cal_of(m, h, "rw95"), 1)) }
  }
  for (g in 1:4) for (m in c("Kernel", "Markov-best")) {
    z <- REG[REG$regime == g & REG$model == m & REG$horizon == h, ]
    put(sprintf("reg%d-%s-%d", g, MKEY[[m]], h), sg(z$skill)); put(sprintf("reg%d-won-%s-%d", g, MKEY[[m]], h), it_(z$won))
  }
}
for (g in 1:4) put(sprintf("reg%d-share", g), nm_(reg_share[g], 1))
if (HAS_VAR) {
  # variant (Kernel-osp): against PeEn ("osp"), against the Kernel model ("ospvk"), against Markov-best ("ospvm")
  put("K-osp", it_(K_v)); put("n-station-months-osp", it_(length(vkey)))
  for (o in names(prior_order)) put(sprintf("osp-order%s", o), it_(prior_order[[o]]))
  for (h in HZ) {
    for (pr in list(c("PeEn", "osp"), c("Kernel", "ospvk"), c("Markov-best", "ospvm"))) {
      put(sprintf("skill-%s-%d", pr[2], h), sg(vinf(pr[1], h, "mean"))); put(sprintf("won-%s-%d", pr[2], h), it_(vinf(pr[1], h, "won")))
      put(sprintf("cilo-%s-%d", pr[2], h), sg(vinf(pr[1], h, "lo"))); put(sprintf("cihi-%s-%d", pr[2], h), sg(vinf(pr[1], h, "hi")))
      put(sprintf("prel-%s-%d", pr[2], h), prel(vinf(pr[1], h, "p")))
    }
    put(sprintf("crps-osp-%d", h), nm_(mean(StnV$crps[StnV$model == VAR & StnV$horizon == h]), 4))
    put(sprintf("cov80-osp-%d", h), sg(CALV$x80[CALV$horizon == h])); put(sprintf("cov95-osp-%d", h), sg(CALV$x95[CALV$horizon == h]))
    put(sprintf("width80-osp-%d", h), sg(CALV$rw80[CALV$horizon == h], 1))
    for (g in 1:4) {
      z <- vreg(as.character(g), VAR, "PeEn", h); put(sprintf("reg%d-osp-%d", g, h), sg(z[["skill"]])); put(sprintf("reg%d-won-osp-%d", g, h), it_(z[["won"]]))
      z <- vreg(as.character(g), VAR, "Markov-best", h); put(sprintf("reg%d-ospvm-%d", g, h), sg(z[["skill"]])); put(sprintf("reg%d-won-ospvm-%d", g, h), it_(z[["won"]]))
      z <- vreg(as.character(g), VAR, "Kernel", h); put(sprintf("reg%d-ospvk-%d", g, h), sg(z[["skill"]])); put(sprintf("reg%d-won-ospvk-%d", g, h), it_(z[["won"]]))
    }
  }
}
put("dkmean-mean", nm_(mean(dkmean), 3))
for (K in K_avail) for (m in c("Kernel", "Markov-best")) {
  vr <- val_allK$val_ms_ratio[val_allK$chosen == m & val_allK$K == K]
  put(sprintf("kval-%s-%d", MKEY[[m]], K), if (length(vr)) nm_(vr, 4) else "\\textbf{n/a}")
  for (h in HZ) { v <- ksens(m, K, h); put(sprintf("ksens-%s-%d-%d", MKEY[[m]], K, h), sg(v[["skill"]]))
                  put(sprintf("ksenswon-%s-%d-%d", MKEY[[m]], K, h), it_(v[["won"]])) }
}
if (!is.null(R$timing)) {
  Tm <- R$timing[R$timing$station %in% ST & R$timing$stage == "test_simulation", ]
  mb <- Fi[Fi$chosen == "Markov-best", c("station", "K", "month", "candidate")]
  for (m in c("Kernel", "Markov-best", "PeEn")) {
    z <- if (m == "Markov-best") { z <- merge(Tm[Tm$K == K_m, ], mb, by = c("station", "K", "month")); z[z$model == z$candidate, ] }
         else Tm[Tm$K == K_k & Tm$model == m, ]
    put(sprintf("ms-per-origin-%s", MKEY[[m]]), if (nrow(z)) nm_(stats::median(1000 * z$seconds / z$n_origins), 1) else "\\textbf{n/a}")
  }
  jj <- J[J$station %in% ST & grepl("^ok", J$status), ]
  put("job-minutes-median", if (nrow(jj)) nm_(stats::median(jj$seconds) / 60, 1) else "\\textbf{n/a}")
}
if (!is.null(R$data_stages)) {
  D <- R$data_stages[R$data_stages$station %in% ST, ]
  dl <- sum(D$rows[D$stage == "daylight"]); qc <- sum(D$rows[D$stage == "qc"])
  put("qc-removed-pct", if (dl > 0 && qc > 0) nm_(100 * (1 - qc / dl), 2) else "\\textbf{n/a}")
}
if (!is.null(EX)) {
  dd <- as.Date(EX$day)
  put("ex-station", meta_of(EX$station)$name)
  put("ex-date", sprintf("%d~%s~%s", as.integer(format(dd, "%d")), month.name[as.integer(format(dd, "%m"))], format(dd, "%Y")))
  put("ex-lead", it_(EX_H)); put("ex-span", it_(EX_SPAN)); put("ex-paths", it_(EX_SHOW)); put("ex-gap", it_(EX_GAP))
  put("ex-qB", it_(round(100 * EX_QB))); put("ex-noon", it_(EX_NOON)); put("ex-core", it_(round(100 * EX_CORE)))
  put("ex-spread", it_(EX_SPREAD)); put("ex-r1-lo", it_(round(100 * EX_R1[1]))); put("ex-r1-hi", it_(round(100 * EX_R1[2])))
  put("ex-start", hhmm(EX$df$time[EX$w[1]])); put("ex-end", hhmm(EX$df$time[EX$w[EX_SPAN]]))
  for (k in names(EX$fans)) { f <- EX$fans[[k]]
    put(sprintf("ex-%s-time", k), hhmm(EX$df$time[f$i]))
    put(sprintf("ex-%s-crps-kernel", k), nm_(f$crpsK, 3)); put(sprintf("ex-%s-crps-peen", k), nm_(f$crpsP, 3)) }
}
oldm <- c(nSt = "n-stations", nSM = "n-station-months", nSMall = "n-station-months-possible", nOrigTot = "n-origins")
lines_out <- c(sprintf("%% Generated by paper_outputs.R on %s from %s%s (%d station(s): %s). Do not edit by hand.",
                       format(Sys.time(), "%Y-%m-%d %H:%M"), normalizePath(res_dir),
                       if (HAS_VAR) paste0(" and variant ", normalizePath(var_dir)) else "", NS, paste(ST, collapse = ", ")),
               "% Use in the text as \\res{key}; a key that does not exist prints in red as [key?].",
               "% Signed values carry their sign (e.g. \\res{skill-kernel-5}); write the unit yourself (\\,\\%).",
               "\\makeatletter",
               "\\providecommand{\\res}[1]{\\@ifundefined{res@#1}{\\textbf{\\textcolor{red}{[#1?]}}}{\\@nameuse{res@#1}}}",
               sprintf("\\@namedef{res@%s}{%s}", names(MAC), unname(MAC)),
               "\\makeatother",
               "% The run-dependent counts of settings/notation.tex, overwritten with the values of this run:",
               sprintf("\\providecommand{\\%s}{}\\renewcommand{\\%s}{%s}", names(oldm), names(oldm), unname(MAC[oldm])))
writeLines(lines_out, file.path(tab_dir, "results_macros.tex"))

# ============================================================ SUPPLEMENT =====
write.csv(metric_pool(Sel, c("station", "month", "regime", "model", "horizon")),
          file.path(sup_dir, "metrics_station_month.csv"), row.names = FALSE)
write.csv(Psel[c("station", "month", "model", "K", "horizon", bins)], file.path(sup_dir, "pit_counts.csv"), row.names = FALSE)
writeLines(c(paste("Results directory:", normalizePath(res_dir)),
             paste("Variant directory:", if (HAS_VAR) sprintf("%s (Kernel-osp at K %d, %d station-months, prior order 1/2/3 in %s)",
                   normalizePath(var_dir), K_v, length(vkey), paste(prior_order, collapse = "/")) else "none"),
             paste("Stations used:", paste(ST, collapse = ", ")),
             if (length(R$skipped)) paste("Stations not used:", paste(names(R$skipped), R$skipped, sep = " = ", collapse = "; ")),
             sprintf("K chosen on validation among {%s}: Kernel %d, Markov-best %d", paste(K_cand, collapse = ","), K_k, K_m),
             paste("Matched station-months:", NSM), paste("Test origins per lead time:", N_ORIG),
             paste("Example:", if (is.null(EX)) "skipped" else sprintf("%s %s, origins A %s, B %s, C %s", EX$station, EX$day,
                   hhmm(EX$df$time[EX$fans$A$i]), hhmm(EX$df$time[EX$fans$B$i]), hhmm(EX$df$time[EX$fans$C$i])))),
           file.path(sup_dir, "run_manifest.txt"))
message("Done: ", NS, " station(s). Figures in ", normalizePath(fig_dir), ", tables and results_macros.tex in ",
        normalizePath(tab_dir))
