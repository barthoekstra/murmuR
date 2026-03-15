# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

`murmuR` (**M**echanistic **U**pwind **R**oute-based **M**igration **M**odelling **U**sing **R**) is an R package combining an **Individual-Based Model (IBM)** for simulating bird migration with **machine learning** to predict migratory bird activity at Dutch weather radar stations: Herwijnen (`nlhrw`) and Den Helder (`nldhl`). The goal is to train LightGBM models that can identify peak migration nights and predict migration intensity from weather and radar data.

## Development Commands

**Load and document the package:**

``` r
devtools::load_all()
devtools::document()
devtools::check()
```

**Run tests:**

``` r
devtools::test()
testthat::test_file("tests/testthat/test-ecmwf.R")  # single file
```

**Enable integration tests** (require data files):

``` r
options(murmuR.data_path = "/data/birdcloudstorage-tvm/ibm-ml-refactor/data/")
devtools::test()
```

## Cluster Setup (Snellius HPC)

``` bash
module load 2024
module load R/4.4.2-gfbf-2024a
```

**Run bird migration simulation on cluster:**

``` bash
Rscript $(Rscript -e 'cat(system.file("scripts/simulate.R", package="murmuR"))') \
  --year 2024 --season autumn --cohort cohort1 --nbirds 100
```

**Submit cluster jobs from project working directory:**

``` bash
Rscript $(Rscript -e 'cat(system.file("scripts/submit_hpo.R", package="murmuR"))')
Rscript $(Rscript -e 'cat(system.file("scripts/submit_fs.R", package="murmuR"))')
Rscript $(Rscript -e 'cat(system.file("scripts/submit_hpo_mbo.R", package="murmuR"))')
Rscript $(Rscript -e 'cat(system.file("scripts/submit_init_benchmarks.R", package="murmuR"))')
```

## Architecture and Data Pipeline

The pipeline has six sequential stages:

1.  **ECMWF Weather Data** (`R/ecmwf.R`, `R/pipeline.R`) — Requests ERA5 reanalysis data for years 2017–2024, stored as NetCDF files. Windows of 3h, 24h, 72h, and 168h with aggregations (sum, slope, min, max, std) are precomputed via `run_ecmwf_preprocessing()`.

2.  **IBM Simulation** (`R/ibm.R`, `inst/scripts/simulate.R`) — An R6 `Bird` class simulates individual trajectories using physics-based movement rules (airspeed, endogenous heading, wind drift, energy tolerance). Two cohorts per season (autumn/spring). Output: `{data_path}/tracks/{year}/{year}_{season}_{cohort}.RDS`.

3.  **Track Processing** (`R/tracks.R`, `R/pipeline.R`) — Simulated tracks are intersected with the radar catchment polygon (`intersect_tracks()`), filtered to single radar passages (`filter_relevant_tracks()`), and aggregated (`aggregate_tracks()`).

4.  **Track Annotation** (`R/annotate.R`, `R/pipeline.R`) — Processed tracks are annotated with: instantaneous ERA5 conditions (`annotate_ecmwf_inst()`), windowed aggregations (`annotate_ecmwf_windowed()`), land-sea mask (`annotate_lsm()`), radar VPTS (`annotate_radar_vpts()`), and solar phenology (`annotate_phenology()`).

5.  **Model Data Assembly** (`R/model_data.R`, `R/vpts.R`) — Annotated tracks are merged with radar vertical profile data and written to parquet files via `write_model_data()` / `run_model_data_pipeline()`.

6.  **ML Training & Evaluation** (`R/learners.R`, `R/task.R`, `R/train.R`, `R/measures.R`) — LightGBM models trained via `mlr3`. Four sampling strategies: `dynamic`, `static_stopover`, `static_stopover_enroute`, `radar`. HPO via `do_hpo()` / `do_hpo_mbo()`, feature selection via `do_fs()`.

## Key R/ Files

| File | Role |
|------------------------------------|------------------------------------|
| `R/constants.R` | Domain constants: `radars_named`, `simulation_area`, `bird_routes`, `ecmwf_windows`, `months_seasons` |
| `R/zzz.R` | `.onLoad()` sets `murmuR.data_path` option; `murmuR_path(...)` path helper |
| `R/ibm.R` | R6 classes: `Bird`, `Environment`, `DataCollection`, `Simulation`; `run_ibm()` |
| `R/annotate.R` | All track annotation functions |
| `R/model_data.R` | Data loading and model-data assembly pipeline |
| `R/measures.R` | 12 custom mlr3 measures (`regr.peaknights`, `regr.propmig`, `regr.nightsneeded`, etc.) |
| `R/learners.R` | `make_learners()` — 6 objectives × 5 transforms = 30 LightGBM learners |
| `R/task.R` | `create_task()` — DuckDB-backed mlr3 TaskRegr from parquet files |
| `R/train.R` | `do_hpo()`, `do_hpo_mbo()`, `do_fs()`, `do_init_model_benchmark()` |
| `R/pipeline.R` | `run_*()` high-level wrappers for each pipeline stage |
| `R/ecmwf.R` | ERA5 request generation + `sum_window()`, `slope_window()`, etc. |
| `R/vpts.R` | `load_vpts()` — loads bioRad vertical profile time series |
| `R/cluster.R` | SSH/rsync orchestration for Snellius HPC |

## Package Conventions

-   **Paths:** all `"data/..."` references use `murmuR_path(...)` which resolves from `getOption("murmuR.data_path")` (default: `"data/"`)
-   **Parallelisation:** `future.apply::future_lapply()` + `progressr` (never `parallel`/`pbmcapply`)
-   **Validation:** `assertthat` for input checks
-   **String formatting:** `glue` (not `sprintf`)
-   **mlr3 learner wrapping:** use `mlr3::as_learner()` (not `mlr3pipelines::as_learner()` — not exported in mlr3pipelines ≤ 0.7.2)
-   **Tests:** testthat v3; integration tests call `skip_if_no_data()` from `helper-data.R`

## Configuration

Constants in `R/constants.R`: - **Years:** 2017–2024; **Seasons:** autumn (Aug–Nov), spring (Feb–May) - **Spatial domain:** −10 to 20°E, 40 to 63°N - **Radars:** `nlhrw` (51.84°N, 5.14°E) and `nldhl` (52.95°N, 4.79°E), 100 km catchment - **IBM pressure level:** 850 hPa - **ECMWF windows:** 3h, 24h, 72h, 168h with functions: sum, slope, min, max, std

## Data Locations

### Path configuration

Set `options(murmuR.data_path = <path>)` before running any data pipeline. The package defaults to `"data/"` (relative). For production use:

``` r
options(murmuR.data_path = "/data/birdcloudstorage-tvm/ibm-ml/data/")
```

### IMPORTANT: read-only source data

**Do NOT write to `/data/birdcloudstorage-tvm/ibm-ml/data/`.** This is the original, read-only data store (\>1 TB). Pipeline output should go to a separate writable location.

### Sample working copy (`ibm-ml-refactor/data/`, \~15 GB)

Coverage: 2017–2018 only; months 08–09 (ECMWF) or 10–11 autumn / 03–04 spring (tracks); radar `nlhrw` only unless noted.

| Path | Contents | Coverage |
|------------------|---------------------------|---------------------------|
| `ecmwf-era5-pressurelevels/{year}/` | ERA5 pressure-level NetCDF | 2017–2018, months 08–09 |
| `ecmwf-era5-singlelevels/{year}/` | ERA5 single-level NetCDF | 2017–2018, months 08–09 |
| `tracks/{year}/` | Raw IBM simulation RDS | 2017–2018, 5 days/season |
| `processed/tracks/radar_annotated_seasons/nlhrw/` | Fully annotated season tracks | 2017–2018 |
| `processed/model_data/nlhrw/` | ML-ready parquet files | 2017–2018 |
| `vpts/nlhrw/` | Vertical profile time series | 2017–2018 |
| `models/hpo/`, `models/hpo_mbo/` | HPO registries | Complete |
| `models/init_benchmarks/` | Initial benchmark RDS | Subset |
| `models/feature_selection/summarised/` | Feature selection summaries | Complete |

### Full source data (`/data/birdcloudstorage-tvm/ibm-ml/data/`, read-only)

Full dataset additionally contains: `ecmwf-era5-singlelevels` 2008–2024; `processed/ecmwf-era5-singlelevels/{sum,slope,min,max,std}/` (\~517 GB); all years for all tracks/processed/models; radar `nldhl` and `nldhl_400km` variants; `models/predictions/`; and `models/plots/`.
