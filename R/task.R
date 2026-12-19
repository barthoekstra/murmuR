#' Create an mlr3 regression task from parquet model-data files
#'
#' Builds a DuckDB-backed mlr3 task by scanning all parquet files matching the
#' given `radar`, `season`, and `sampling` combination. The `year` column is
#' used as a grouping variable so that cross-validation folds contain entire
#' years. A sensible set of non-predictive columns is excluded from features
#' automatically.
#'
#' @param radar Character string radar code, e.g. `"nlhrw"`.
#' @param season Character string: `"autumn"` or `"spring"`.
#' @param sampling Character string sampling strategy. One of:
#'   - `"dynamic"` — instantaneous conditions at each time step
#'   - `"static_stopover"` — aggregated window features during stopovers
#'   - `"static_stopover_enroute"` — features during active migration events
#'   - `"radar"` — radar reflectivity-based features
#' @param dataset Character string: `"hourly"` (default) uses
#'   `_3km_noninterpolated.parquet` files; any other value uses `_3km.parquet`.
#'
#' @return An mlr3 [mlr3::TaskRegr] object with target `"dens"` and features
#'   selected according to `sampling`.
#'
#' @export
create_task <- function(radar, season, sampling = "dynamic", dataset = "hourly") {
  assertthat::assert_that(
    is.character(radar),   length(radar)   == 1L,
    is.character(season),  season  %in% c("autumn", "spring"),
    is.character(sampling),
    is.character(dataset), length(dataset) == 1L
  )

  usesims   <- if (sampling %in% c("static_stopover", "static_stopover_enroute")) "_nosims" else ""
  basepath   <- murmuR_path(glue::glue(
    "processed/model_data/{radar}/{radar}_*_{season}{usesims}_3km"
  ))
  suffix     <- if (dataset == "hourly") "_noninterpolated.parquet" else ".parquet"
  parquet_files <- sort(Sys.glob(paste0(basepath, suffix)))

  if (length(parquet_files) == 0L) {
    stop(glue::glue("No parquet files found for {radar} / {season} / {sampling}"))
  }

  tictoc::tic("Preparing DuckDB data backend")

  duckdb_reconnector <- function(files) {
    force(files)
    function() {
      # Keep the same row numbers for features, observations and held-out years.
      con <- DBI::dbConnect(duckdb::duckdb(), config = list(threads = "1"))
      query <- sprintf(
        "CREATE OR REPLACE VIEW 'mlr3db_view' AS SELECT *, row_number() OVER () AS mlr3_row_id FROM parquet_scan(['%s'])",
        paste0(files, collapse = "','")
      )
      DBI::dbExecute(con, query)
      con
    }
  }

  connect <- duckdb_reconnector(parquet_files)
  data_backend <- mlr3db::DataBackendDuckDB$new(
    connect(), table = "mlr3db_view", primary_key = "mlr3_row_id", connector = connect
  )

  task_id <- paste0("migpred_", sampling)
  task    <- mlr3::as_task_regr(
    data_backend,
    target = "dens",
    id     = task_id,
    label  = paste0("Migration Prediction (", sampling, " sampling)")
  )
  tictoc::toc()

  task$set_col_roles(cols = "year", roles = "group")

  non_pred_features <- c(
    "datetime", "tidx", "tidx_orig",
    "vid", "mt", "mtr", "mtr_low",
    "period_mtr", "period_rank_mtr", "prop_mtr",
    "period_vid", "period_rank_vid", "prop_vid",
    "day_num", "night_num", "interpolated"
  )
  phenology_features <- c("yday", "solar_elev", "solar_elevation_change", "solar_azim", "height")
  dropped_features   <- c(
    "rdr_wa_distance_to_opt", "rdr_wind_assist", "rdr_theta",
    "rdr_wind_dir", "rdr_wind_speed", "rdr_wind_to", "rdr_opt_alt",
    "fl_inst_gh", "fl_inst_z"
  )

  if (sampling %in% c("dynamic", "static_stopover_enroute")) {
    train_features <- setdiff(task$feature_names, c(non_pred_features, dropped_features))
  } else if (sampling == "static_stopover") {
    train_features <- task$feature_names[
      stringr::str_starts(task$feature_names, "rdr_") |
      stringr::str_starts(task$feature_names, "stp_")
    ]
    train_features <- setdiff(train_features, dropped_features)
    train_features <- c(phenology_features, train_features)
  } else {
    train_features <- task$feature_names[stringr::str_starts(task$feature_names, "rdr_")]
    train_features <- setdiff(train_features, dropped_features)
    train_features <- c(phenology_features, train_features)
  }

  if (sampling != "dynamic") train_features <- setdiff(train_features, "nr_birds")
  task$select(train_features)
  task
}
