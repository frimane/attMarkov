#!/usr/bin/env Rscript

# each job is single-threaded
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")

args <- commandArgs(trailingOnly = TRUE)
flags <- c("--config", "--stations", "--months", "--workers", "--preset")
get_arg <- function(flag) { i <- match(flag, args); if (is.na(i) || i == length(args)) NULL else args[[i + 1L]] }
unknown <- setdiff(args[startsWith(args, "--")], flags)
if (length(unknown)) stop("Unknown option(s): ", paste(unknown, collapse = " "), ". Allowed: ", paste(flags, collapse = " "))
ints <- function(x) as.integer(trimws(strsplit(x, ",", fixed = TRUE)[[1]]))

here <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
root <- if (length(here)) dirname(normalizePath(here)) else getwd()
source(file.path(root, "R", "init.R"))
load_project(root)

override <- list()
if (!is.null(get_arg("--months"))) override$months <- ints(get_arg("--months"))
if (!is.null(get_arg("--workers"))) override$workers <- max(1L, as.integer(get_arg("--workers")))
if (!is.null(get_arg("--stations"))) override$stations <- trimws(strsplit(get_arg("--stations"), ",", fixed = TRUE)[[1]])
cfg_path <- if (is.null(get_arg("--config"))) file.path(root, "config.yml") else get_arg("--config")
cfg <- load_config(cfg_path, get_arg("--preset"), override)

if (!dir.exists(cfg$data_dir)) stop("data_dir not found: ", cfg$data_dir)
available <- find_stations(cfg)
if (!length(available)) stop("No files matching ", cfg$file_pattern, " found in ", cfg$data_dir)
cfg$stations <- if (identical(tolower(as.character(cfg$stations)), "all")) available else as.character(unlist(cfg$stations))
if (length(miss <- setdiff(cfg$stations, available))) stop("Requested stations have no files: ", paste(miss, collapse = ", "))
cfg$workers <- max(1L, as.integer(cfg$workers))

dir.create(cfg$output_dir, recursive = TRUE, showWarnings = FALSE)
yaml::write_yaml(cfg, file.path(cfg$output_dir, "config_resolved.yml"))
message("preset '", cfg$preset, "': ", length(cfg$stations), " station(s), ", cfg$workers, " worker(s), output in ",
        normalizePath(cfg$output_dir))
run_all(cfg)
message("Finished. Tables are in ", normalizePath(cfg$output_dir))
