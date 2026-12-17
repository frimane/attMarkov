# Kernel model for probabilistic minute-scale solar forecasting

This repository accompanies the paper *Attention over past skies: probabilistic minute-scale solar irradiance forecasting with a Markov prior*. It contains the forecasting model, the data pipeline for BSRN and CAMS McClear, the experiment code and the script that produces the figures and tables of the paper.

The code is written in R, with the inner loops in C++ through Rcpp.

## Overview

The model forecasts the clear-sky index (measured GHI divided by McClear clear-sky GHI) from 1 to 10 minutes ahead as an ensemble of sample paths. The forecast combines analogue retrieval from the training record with a Markov chain prior. No parameters are fitted by optimisation; a small set of settings is selected on a validation year. Persistence, a persistence ensemble (PeEn) and Markov chain models are included as references.

Full details of the method and the evaluation are given in the paper.

## Requirements

- R 4.x and a C++ compiler 
- R packages `Rcpp` and `yaml`; `data.table` is optional but speeds up reading
- For the data download: `curl`, `httr`, `maps`, a BSRN FTP account and a SoDa account
- For the figures: `maps`

```r
install.packages(c("Rcpp", "yaml", "data.table", "curl", "httr", "maps"))
```

## Data

`data/bsrn_mcclear_aligned_qc.R` downloads the one-minute BSRN measurements and the McClear clear-sky values, aligns them on a common UTC grid, applies the quality checks and writes one CSV per station-year. Credentials are read from `~/.Renviron`:

```
BSRN_USER=bsrn_username
BSRN_PASS=bsrn_password
SODA_EMAIL=registered_soda_email
```

Run the script from the `data` folder:

```sh
cd data
Rscript bsrn_mcclear_aligned_qc.R
cd ..
```

Stations and the train, validation and test years are set at the top of the script. Raw downloads are cached in `data/data_raw`, so an interrupted run resumes where it stopped.

Other data can be used if it follows the same format: one file per station-year named `bsrn_mcclear_<station>_<year>.csv`, with the columns `date_time_utc`, `ghi_w_m2`, `clear_sky_ghi_w_m2`, `zenith_angle_deg` and `split` (`train`, `validation` or `test`). Without BSRN QC flags, set `qc_filter: none` in `config.yml`.

## Running the experiment

All settings are in `config.yml`.

```sh
Rscript main.R                    # main experiment
Rscript main.R --preset variant   # model variant reported in the paper
```

Stations, months and the number of parallel workers can be set on the command line:

```sh
Rscript main.R --stations abs,cab --months 1,7 --workers 4
```

Each job covers one station, one calendar month and one number of classes. Completed jobs are saved, so a stopped run can be restarted. Reduce `workers` if memory is limited.

The output folder holds the scores per station, month, model and lead time (`all_stations_scores.csv`), the validation results for every candidate setting (`all_stations_fits.csv`), additional diagnostics, the trained models under `jobs/` and the resolved configuration.

## Forecasting with a saved model

```r
source("R/init.R")
load_project(".")

model <- load_model("cab", K = 60, month = 7, out_dir = "results_qc")

# history: recent clear-sky index values, consecutive daylight minutes, newest last
paths <- forecast_paths(model, history, n_paths = 200, horizon = 10, seed = 1)

apply(paths, 2, quantile, c(0.1, 0.5, 0.9))
```

Use `name = "Markov-best"`, `"Markov-1"` or `"PeEn"` to obtain the reference models from the same job.

## Reproducing the paper outputs

```sh
Rscript scripts/paper_outputs.R results_v1 results_v2 path_to_save_outputs .
```

This writes the figures, the tables and a file of LaTeX macros with the numbers used in the text. Use `none` in place of `results_v2` to omit the variant. Stations can be excluded with `DROP_STATIONS`, for example `DROP_STATIONS=xxx`.

## Repository layout

```
main.R                           experiment entry point
config.yml                       settings and presets
R/                               data handling, models, scoring, analysis
src/solar.cpp                    C++ routines
data/bsrn_mcclear_aligned_qc.R   data download and quality control
scripts/paper_outputs.R          figures and tables
```

## Citation

Please cite the paper if you use this code. The reference will be updated on publication.

Frimane, Â. *Attention over past skies: probabilistic minute-scale solar irradiance forecasting with a Markov prior*. Under review.

Data sources: BSRN, Driemel et al. (2018), *Earth System Science Data* 10, 1491–1501; CAMS McClear, Lefèvre et al. (2013), *Atmospheric Measurement Techniques* 6, 2403–2418.

## License

This project is licensed under the GNU General Public License v3.0. See `LICENSE` for details.

## Contact

Âzeddine Frimane, azeddine.frimane@yahoo.com
