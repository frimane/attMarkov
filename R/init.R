# Loading the project: R files, compiled C++, and the config.

load_project <- function(root = ".", cpp = TRUE) {
  for (f in c("data", "models", "sampler", "score", "experiment", "predict", "analysis"))
    source(file.path(root, "R", paste0(f, ".R")), local = FALSE)
  if (cpp) {
    if (!requireNamespace("Rcpp", quietly = TRUE))
      stop("Package Rcpp is required: install.packages(\"Rcpp\") (needs a C++ compiler)", call. = FALSE)
    compile_solar(root)
  }
  invisible(root)
}

# Compile src/solar.cpp; cacheDir keeps the compiled library between sessions until it changes.
compile_solar <- function(root) {
  Rcpp::sourceCpp(file.path(root, "src", "solar.cpp"), cacheDir = file.path(root, ".cpp_cache"),
                  env = globalenv())
  invisible(TRUE)
}

# yaml file -> preset applied -> command-line overrides -> checked list
load_config <- function(path = "config.yml", preset = NULL, override = list()) {
  if (!requireNamespace("yaml", quietly = TRUE))
    stop("Package yaml is required to read the config: install.packages(\"yaml\")", call. = FALSE)
  if (!file.exists(path)) stop("Config file not found: ", path, call. = FALSE)
  cfg <- yaml::read_yaml(path)
  if (!is.null(preset)) cfg$preset <- preset
  pr <- cfg$presets[[cfg$preset]]
  if (is.null(pr) && !cfg$preset %in% names(cfg$presets))
    stop("Unknown preset '", cfg$preset, "'; available: ", paste(names(cfg$presets), collapse = ", "), call. = FALSE)
  cfg$presets <- NULL
  cfg <- utils::modifyList(cfg, pr)
  cfg <- utils::modifyList(cfg, override)
  # yaml returns a list, not a vector, when a sequence mixes integers and decimals (e.g. [0.5, 1]);
  # C++ needs plain numeric vectors
  for (nm in names(cfg)) if (is.list(cfg[[nm]]) && length(cfg[[nm]]) && all(vapply(cfg[[nm]], function(v) is.numeric(v) && length(v) == 1L, logical(1))))
    cfg[[nm]] <- unlist(cfg[[nm]], use.names = FALSE)
  check_config(cfg)
  cfg
}

check_config <- function(cfg) {
  bad <- function(...) stop("Config error: ", ..., call. = FALSE)
  if (!identical(cfg$split_mode, "provided")) bad("split_mode must be 'provided'")
  if (!grepl("{station}", cfg$file_pattern, fixed = TRUE)) bad("file_pattern must contain {station}")
  if (!all(cfg$report_horizons %in% seq_len(cfg$horizon))) bad("report_horizons must lie within 1..horizon")
  if (max(cfg$markov_orders, cfg$kernel_m) > cfg$lmax) bad("markov_orders and kernel_m must not exceed lmax")
  if (cfg$n_samples < 2 || cfg$val_samples < 2) bad("n_samples and val_samples must be at least 2")
  if (!all(cfg$months %in% 1:12)) bad("months must be in 1..12")
  if (any(unlist(cfg[c("markov_smooth", "kernel_tau", "kernel_alpha")]) <= 0)) bad("smoothing, tau and alpha must be positive")
  if (min(cfg$K) < 2) bad("K must be at least 2")
  if (max(cfg$K) > 255) bad("K must be at most 255")
  if (!1L %in% cfg$markov_orders) bad("markov_orders must contain 1: Markov-1 is a reference model")
  if (!isTRUE(as.character(cfg$kernel_prior) %in% c("best", "1")))
    bad("kernel_prior must be 1 (first-order chain) or best (order-selected chain)")
  if (!isTRUE(cfg$qc_filter %in% c("none", "ghi", "strict"))) bad("qc_filter must be none, ghi or strict")
  if (any(cfg$kernel_m * log2(max(cfg$K)) > 63)) bad("K^m must stay below 2^63 (reduce K or kernel_m)")
  invisible(cfg)
}
