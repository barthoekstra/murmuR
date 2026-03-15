# auguR

**Simulation-Informed Forecasting of Bird Migration**

<!-- badges: start -->
<!-- badges: end -->

> *In ancient Rome, [augures](https://en.wikipedia.org/wiki/Augury) were priests who interpreted the will of the gods by studying the flight patterns of birds. This package follows in that tradition -- simulating bird flight to forecast migration peaks.*

`auguR` is an R package that combines a physics-aware **individual-based model (IBM)** of nocturnal bird migration with **gradient-boosted tree machine learning** (LightGBM) to forecast altitude-resolved bird densities at weather radar stations. By using simulated migration tracks to dynamically sample environmental conditions along biologically plausible routes, the hybrid framework improves forecasts of rare peak migration events compared to conventional fixed-location sampling -- the events that matter most for conservation interventions such as wind turbine curtailment, lights-out campaigns, and aviation safety.

## Overview

Nocturnal bird migration is highly pulsed: a handful of peak nights account for a large share of seasonal movement. Accurately predicting these peaks is critical for dynamic aeroconservation, yet challenging with standard data-driven approaches. `auguR` addresses this by:

1. **Simulating migration trajectories** -- An IBM generates plausible nocturnal flight tracks under dynamic wind conditions across Europe, distinguishing stopover and en-route phases.
2. **Dynamically sampling environmental conditions** -- Simulated tracks define *where* and *when* to extract weather data (ERA5 reanalysis), producing biologically informed predictors that reflect conditions migrants actually experience.
3. **Training altitude-resolved ML forecasts** -- LightGBM models predict full vertical profiles of bird density (50 m resolution, 50--3000 m) at Dutch weather radar stations, enabling altitude-specific risk assessment.

This simulation-informed sampling outperforms conventional fixed-location sampling on conservation-relevant metrics (peak night detection, proportion of seasonal migration captured), while maintaining comparable performance on standard metrics (RMSE, R^2).

## Key results

Using leave-one-year-out cross-validation over 8 years (2017--2024) of Dutch weather radar data:

- **Peak night detection**: models correctly identify 5--7 out of 10 peak migration nights per season
- **Curtailment efficiency**: a 100-hour curtailment budget captures 17--32% of seasonal migration; 50% coverage requires 224--365 hours
- **Dynamic vs. fixed sampling**: dynamic sampling improves 100-hour migration coverage by 4--21% and reduces hours needed for 50% coverage by 4--10% relative to radar-only models

## Pipeline architecture

The package implements a six-stage data pipeline:

```
ECMWF ERA5 weather data
        |
        v
  IBM simulation (150,000 birds x 16 seasons)
        |
        v
  Track processing (radar catchment intersection & filtering)
        |
        v
  Track annotation (weather, land-sea mask, radar VPTS, phenology)
        |
        v
  Model data assembly (parquet files via DuckDB)
        |
        v
  ML training & evaluation (LightGBM via mlr3, HPO, feature selection)
```

## Installation

### Prerequisites

`duckdb` should be installed from a pre-built binary to avoid long compilation times:

```r
install.packages("duckdb", repos = sprintf(
  "https://p3m.dev/cran/latest/bin/linux/manylinux_2_28-%s/%s",
  R.version["arch"], substr(getRversion(), 1, 3)
))
```

### Install auguR

```r
# install.packages("remotes")
remotes::install_github("barthoekstra/auguR")
```

### System requirements

- R >= 4.1.0
- For HPC (Snellius): `module load 2024 && module load R/4.4.2-gfbf-2024a`

## Quick start

```r
library(auguR)

# Set the path to your data directory
options(auguR.data_path = "/path/to/your/data/")

# Run the full pipeline for a radar, year and season
run_ecmwf_preprocessing(year = 2024, season = "autumn")
run_track_processing_pipeline(year = 2024, season = "autumn", radar = "nlhrw")
run_annotation_pipeline(year = 2024, season = "autumn", radar = "nlhrw")
run_model_data_pipeline(radar = "nlhrw")

# Run IBM simulations on HPC cluster
start_ibm_simulations_cluster(year = 2024, season = "autumn", nbirds = 75000)
```

## Running IBM simulations

Simulations can be run locally or on an HPC cluster:

```bash
# Single simulation
Rscript $(Rscript -e 'cat(system.file("scripts/simulate.R", package="auguR"))') \
  --year 2024 --season autumn --cohort cohort1 --nbirds 100

# Submit HPO jobs on cluster
Rscript $(Rscript -e 'cat(system.file("scripts/submit_hpo.R", package="auguR"))')
```

## Package structure

| File | Description |
|------|-------------|
| `R/ibm.R` | R6 classes for the individual-based model (`Bird`, `Environment`, `Simulation`) |
| `R/ecmwf.R` | ERA5 reanalysis data requests and windowed aggregations |
| `R/tracks.R` | Track intersection, filtering and aggregation |
| `R/annotate.R` | Environmental annotation of simulated tracks |
| `R/model_data.R` | Model-ready data assembly pipeline |
| `R/learners.R` | LightGBM learner configuration (6 objectives x 5 transforms) |
| `R/task.R` | DuckDB-backed mlr3 task creation from parquet |
| `R/train.R` | Hyperparameter optimization, feature selection, benchmarking |
| `R/measures.R` | 12 custom mlr3 measures for conservation-relevant evaluation |
| `R/pipeline.R` | High-level `run_*()` pipeline wrappers |
| `R/constants.R` | Domain constants (radars, spatial bounds, ECMWF windows) |
| `R/cluster.R` | SSH/rsync orchestration for Snellius HPC |

## Configuration

Key domain constants (defined in `R/constants.R`):

- **Radars**: Herwijnen (`nlhrw`, inland) and Den Helder (`nldhl`, coastal), 100 km catchment
- **Study period**: 2017--2024
- **Seasons**: autumn (Aug--Nov), spring (Feb--May)
- **Spatial domain**: 10W--20E, 40N--63N
- **IBM wind data**: ERA5 at 850 hPa
- **ECMWF aggregation windows**: 3h, 24h, 72h, 168h with sum, slope, min, max, std

## Citation

If you use `auguR` in your research, please cite:

> [tbd]

## License

MIT
