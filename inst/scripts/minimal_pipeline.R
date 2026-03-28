#!/usr/bin/env Rscript
# ===========================================================================
# murmuR — minimal end-to-end pipeline example
#
# Demonstrates the full pipeline from IBM simulation → model evaluation on a
# small sample dataset (2 years, 1 radar, autumn only, 2 ERA5 months).
#
# CONFIGURATION
#   Set DATA_PATH to any writable directory that already contains ERA5 NetCDF
#   files under ecmwf-era5-pressurelevels/ and ecmwf-era5-singlelevels/, and
#   VPTS RDS files under vpts/.  All other outputs are written there too.
#
#   The default points to the ibm-ml-refactor sample store which covers
#   2017–2018, months 08–09.  Swap DATA_PATH to run on your own data.
#
# COMPARISON
#   At the end the script optionally compares evaluation metrics against a
#   reference run (e.g. the full production pipeline).  Point
#   REFERENCE_DATA_PATH at that store, or leave it as NA to skip.
#
# USAGE
#   Rscript minimal_pipeline.R
#   Rscript minimal_pipeline.R --data-path /my/data --ref-path /ref/data
# ===========================================================================

suppressPackageStartupMessages({
  library(murmuR)
  library(data.table)
  library(future.apply)
  library(progressr)
})

# ---------------------------------------------------------------------------
# Parse optional command-line arguments
# ---------------------------------------------------------------------------
args_raw <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default) {
  idx <- which(args_raw == flag)
  if (length(idx) && length(args_raw) > idx) args_raw[[idx + 1]] else default
}

DATA_PATH      <- get_arg("--data-path",
                           Sys.getenv("MURMUR_DATA_PATH",
                             "/data/birdcloudstorage-tvm/ibm-ml-refactor/data/"))
REFERENCE_PATH <- get_arg("--ref-path",
                           Sys.getenv("MURMUR_REF_PATH", NA_character_))

options(murmuR.data_path = DATA_PATH)
future::plan(future::multisession, workers = max(1L, future::availableCores() - 1L))
progressr::handlers("progress")
options(future.globals.maxSize = 100000 * 1024^2)

# ---------------------------------------------------------------------------
# Pipeline parameters
# ---------------------------------------------------------------------------
YEARS    <- c(2017L, 2018L)
SEASONS  <- "autumn"
RADARS   <- "nlhrw"
NBIRDS   <- 50L     # birds per simulation replicate   (increase for production)
NSIMS    <- 2L      # simulation replicates per cohort (increase for production)
SAMPLING <- c("dynamic", "radar")   # sampling strategies to benchmark

cat(sprintf(
  "\n=== murmuR minimal pipeline ===\n  Data path : %s\n  Years     : %s\n",
  DATA_PATH, paste(YEARS, collapse = ", ")
))

# Helper: simple section banner
banner <- function(n, title) {
  message(sprintf("\n[%d/8] %s", n, title))
  message(strrep("-", nchar(title) + 6))
}

# ===========================================================================
# 1. IBM simulation
# ===========================================================================
banner(1, "IBM simulation")

run_ibm_pipeline(
  years    = YEARS,
  seasons  = SEASONS,
  nbirds   = NBIRDS,
  nsims    = NSIMS,
  overwrite = FALSE
)

# ===========================================================================
# 2. ECMWF single-level preprocessing (rolling-window aggregations)
# ===========================================================================
banner(2, "ECMWF preprocessing")

run_ecmwf_preprocessing(
  years    = YEARS,
  seasons  = SEASONS,
  windows  = ecmwf_windows,
  funcs    = ecmwf_functions,
  overwrite = FALSE
)

# ===========================================================================
# 3. Track processing
# ===========================================================================
banner(3, "Track processing")

run_track_processing_pipeline(
  radars   = RADARS,
  years    = YEARS,
  seasons  = SEASONS,
  overwrite = FALSE
)

# ===========================================================================
# 4. VPTS loading
# ===========================================================================
banner(4, "VPTS loading")

run_vpts_pipeline(
  radars   = RADARS,
  years    = YEARS,
  seasons  = SEASONS,
  overwrite = FALSE
)

# ===========================================================================
# 5. Annotation
# ===========================================================================
banner(5, "Annotation")
# Months for which ERA5 files are missing (10-11) are silently skipped
# inside run_annotation_pipeline via tryCatch.
run_annotation_pipeline(
  radars  = RADARS,
  years   = YEARS,
  seasons = SEASONS
)

# ===========================================================================
# 6. Model data assembly
# ===========================================================================
banner(6, "Model data assembly")

run_model_data_pipeline(
  radars   = RADARS,
  years    = YEARS,
  seasons  = SEASONS,
  use_sims = c(TRUE, FALSE),
  quickrun = TRUE          # only write variant up to 3km hourly data
)

# ===========================================================================
# 7. Feature selection (Tweedie learner, per sampling strategy)
# ===========================================================================
banner(7, "Feature selection")

tweedie_learner <- mlr3::lrn(
  "regr.lightgbm",
  objective   = "tweedie",
  verbose     = 0L,
  num_threads = max(1L, parallel::detectCores() - 1L)
)

for (radar in RADARS) {
  for (season in SEASONS) {
    for (sampling in SAMPLING) {
      do_fs(
        learner  = tweedie_learner,
        radar    = radar,
        season   = season,
        sampling = sampling,
        test     = FALSE
      )
    }
  }
}

# ===========================================================================
# 8. Initial model benchmark (leave-one-year-out CV)
# ===========================================================================
banner(8, "Initial model benchmark")

for (radar in RADARS) {
  for (season in SEASONS) {
    for (sampling in SAMPLING) {
      do_init_model_benchmark(
        radar    = radar,
        season   = season,
        sampling = sampling,
        learner  = tweedie_learner
      )
    }
  }
}

# ===========================================================================
# Summary & optional comparison with reference pipeline
# ===========================================================================
message("\n=== Results ===")

score_files <- Sys.glob(murmuR_path(
  "models/benchmarks/*_score.RDS"
))

if (length(score_files) == 0L) {
  message("No benchmark score files found.")
} else {
  scores_minimal <- lapply(score_files, readRDS) |>
    data.table::rbindlist(fill = TRUE) |>
    dplyr::rename(dplyr::any_of(c(regr.rsq = "rsq"))) |>
    dplyr::select(dplyr::any_of(c(
      "radar", "season", "sampling", "iteration",
      "regr.rmse", "regr.rsq",
      "regr.peaknights", "regr.propmigrtt", "regr.nightsneededrtt"
    ))) |>
    dplyr::group_by(radar, season, sampling) |>
    dplyr::summarise(
      RMSE          = round(mean(regr.rmse,             na.rm = TRUE), 3),
      R2            = round(mean(regr.rsq,              na.rm = TRUE), 3),
      peak_nights   = round(mean(regr.peaknights,       na.rm = TRUE), 2),
      prop_mig_rtt  = round(mean(regr.propmigrtt,       na.rm = TRUE), 3),
      .groups = "drop"
    )

  message("\nMinimal pipeline — mean CV scores:")
  print(as.data.frame(scores_minimal))

  # ---- Optional comparison with reference ----
  if (!is.na(REFERENCE_PATH) && dir.exists(REFERENCE_PATH)) {
    ref_score_files <- c(
      Sys.glob(file.path(REFERENCE_PATH, "models/benchmarks/*_score.RDS")),
      Sys.glob(file.path(REFERENCE_PATH, "models/init_benchmarks/*_score.RDS"))
    )
    if (length(ref_score_files) > 0L) {
      scores_ref <- lapply(ref_score_files, readRDS) |>
        data.table::rbindlist(fill = TRUE) |>
        dplyr::rename(dplyr::any_of(c(regr.rsq = "rsq"))) |>
        dplyr::filter(
          radar   %in% RADARS,
          season  %in% SEASONS,
          sampling %in% SAMPLING
        ) |>
        dplyr::select(dplyr::any_of(c(
          "radar", "season", "sampling",
          "regr.rmse", "regr.rsq",
          "regr.peaknights", "regr.propmigrtt"
        ))) |>
        dplyr::group_by(radar, season, sampling) |>
        dplyr::summarise(
          RMSE         = round(mean(regr.rmse,       na.rm = TRUE), 3),
          R2           = round(mean(regr.rsq,         na.rm = TRUE), 3),
          peak_nights  = round(mean(regr.peaknights,  na.rm = TRUE), 2),
          prop_mig_rtt = round(mean(regr.propmigrtt,  na.rm = TRUE), 3),
          .groups = "drop"
        )

      comparison <- dplyr::full_join(
        scores_minimal |> dplyr::rename_with(\(x) paste0(x, "_minimal"),
                                              -c(radar, season, sampling)),
        scores_ref     |> dplyr::rename_with(\(x) paste0(x, "_ref"),
                                              -c(radar, season, sampling)),
        by = c("radar", "season", "sampling")
      )

      message("\nComparison: minimal vs. reference pipeline")
      message("(Note: minimal uses ", NBIRDS, " birds × ", NSIMS,
              " sims; reference likely uses many more)")
      print(as.data.frame(comparison))

      # Save comparison table
      comp_path <- file.path(DATA_PATH, "models/benchmarks/comparison_minimal_vs_ref.csv")
      utils::write.csv(comparison, comp_path, row.names = FALSE)
      message("Comparison saved to: ", comp_path)
    } else {
      message("No benchmark score files found in reference path — skipping comparison.")
    }
  } else {
    message(paste0(
      "\nTo compare with a reference pipeline, re-run with:\n",
      "  Rscript minimal_pipeline.R --ref-path /path/to/reference/data\n",
      "  (or set MURMUR_REF_PATH environment variable)"
    ))
  }
}

message("\n=== Minimal pipeline complete ===\n")
message("All outputs written to: ", DATA_PATH)

