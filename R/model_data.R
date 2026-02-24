#' Build a season datetime → tidx mapping
#'
#' @param year Integer year.
#' @param season Character string: `"autumn"` or `"spring"`.
#'
#' @return A `data.table` with columns `tidx` (integer) and `datetime`
#'   (POSIXct, UTC), keyed on `tidx`.
#'
#' @keywords internal
season_datetimes <- function(year, season) {
  startmonth <- min(months_seasons[[season]])
  endmonth   <- max(months_seasons[[season]])

  datetimes <- seq.POSIXt(
    from = as.POSIXct(glue::glue("{year}-{startmonth}-01 00:00:00"), tz = "UTC"),
    to   = as.POSIXct(glue::glue("{year}-{endmonth + 1}-01 00:00:00"), tz = "UTC") -
             lubridate::hours(1),
    by   = "1 hour"
  )
  dt <- data.table::data.table(tidx = seq_along(datetimes), datetime = datetimes)
  data.table::setkey(dt, tidx)
  dt
}

#' Load simulated bird tracks for a radar / year / season combination
#'
#' Reads the migrating-bird track RDS and the non-migrating random-sample RDS,
#' combines them (non-migrating only for time-steps not in the migrating set),
#' and returns a keyed `data.table`.
#'
#' @param radar Character string radar code.
#' @param year Integer year.
#' @param season Character string season.
#'
#' @return A `data.table` keyed on `(tidx, bird)` with a `migration` column.
#'
#' @export
simulated_birds <- function(radar, year, season) {
  basepath <- murmuR_path(glue::glue(
    "processed/tracks/radar_seasons/{radar}/{radar}_{year}_{season}"
  ))
  mig_tracks  <- data.table::as.data.table(readRDS(paste0(basepath, ".RDS")))
  mig_tracks[, migration := TRUE]
  mig_maxid   <- max(mig_tracks$bird)

  nomig_tracks <- data.table::as.data.table(readRDS(paste0(basepath, "_nomig.RDS")))
  nomig_tracks[, `:=`(migration = FALSE, bird = bird + mig_maxid)]

  tidx_only_nomig   <- nomig_tracks[!tidx %in% mig_tracks$tidx, unique(tidx)]
  nomig_include     <- nomig_tracks[tidx %in% tidx_only_nomig]

  result <- data.table::rbindlist(list(mig_tracks, nomig_include),
                                  use.names = TRUE, fill = TRUE)
  data.table::setkey(result, tidx, bird)
  result
}

#' Load instantaneous ERA5 condition annotations
#'
#' Reads and merges the `sl_instant`, `pl_instant`, and `sl_lsm` annotation
#' RDS files for a given radar / year / season into a single keyed
#' `data.table`.
#'
#' @param radar Character string radar code.
#' @param year Integer year.
#' @param season Character string season.
#' @param nomig Logical. If `TRUE`, load the non-migrating (`_nomig`) variant.
#'   Defaults to `FALSE`.
#'
#' @return A `data.table` keyed on `(tidx, bird)`.
#'
#' @export
load_instantaneous_conditions <- function(radar, year, season, nomig = FALSE) {
  suffixes  <- c("sl_instant", "pl_instant", "sl_lsm")
  basepaths <- murmuR_path(glue::glue(
    "processed/tracks/radar_annotated_seasons/{radar}/{radar}_{year}_{season}_{suffixes}"
  ))
  if (nomig) basepaths <- paste0(basepaths, "_nomig")

  annotations <- lapply(paste0(basepaths, ".RDS"), readRDS)
  for (ann in annotations) data.table::setkeyv(ann, c("tidx", "bird"))

  result <- annotations[[1]]
  for (i in seq(2, length(annotations))) {
    result <- merge(result, annotations[[i]])
  }
  result
}

#' Load stopover condition annotations
#'
#' Reads `sl_instant`, `sl_windowed`, and `sl_lsm` RDS files, reduces each to
#' one row per bird (first stop), and merges into a single `data.table`.
#' Renames `inst_*` columns to `stp_*` and drops sea-based stopovers.
#'
#' @inheritParams load_instantaneous_conditions
#'
#' @return A `data.table` with one row per bird.
#'
#' @export
load_stopover_conditions <- function(radar, year, season, nomig = FALSE) {
  suffixes  <- c("sl_instant", "sl_windowed", "sl_lsm")
  basepaths <- murmuR_path(glue::glue(
    "processed/tracks/radar_annotated_seasons/{radar}/{radar}_{year}_{season}_{suffixes}"
  ))
  if (nomig) basepaths <- paste0(basepaths, "_nomig")

  annotations <- lapply(paste0(basepaths, ".RDS"), readRDS)
  names(annotations) <- suffixes

  for (i in seq_along(annotations)) {
    data.table::setkeyv(annotations[[i]], c("tidx", "bird"))
    if (suffixes[[i]] %in% c("sl_instant", "sl_lsm")) {
      annotations[[i]] <- annotations[[i]][, .SD[1], by = bird]
    }
  }

  result <- annotations[[1]]
  for (i in seq(2, length(annotations))) result <- merge(result, annotations[[i]])

  remove_cols <- intersect(c("stp_time", "stp_datetime", "geometry"), names(result))
  if (length(remove_cols) > 0L) result[, (remove_cols) := NULL]

  stp_cols <- stringr::str_replace(names(result), "^inst_", "stp_")
  data.table::setnames(result, stp_cols)

  result <- result[stp_lsm > 0]
  result
}

#' Load phenology annotations for a radar / year / season
#'
#' @inheritParams load_instantaneous_conditions
#'
#' @return A `data.table` with columns `tidx`, `datetime`, `yday`,
#'   `solar_elev`, `solar_azim`, `solar_elevation_change`.
#'
#' @export
load_phenology <- function(radar, year, season) {
  readRDS(murmuR_path(glue::glue(
    "processed/tracks/radar_annotated_seasons/{radar}/{radar}_{year}_{season}_phenol.RDS"
  )))
}

#' Load radar profile annotations for a radar / year / season
#'
#' @inheritParams load_instantaneous_conditions
#'
#' @return A `data.table` with `datetime`, `height`, and `rdr_*` columns.
#'
#' @export
load_radar_annotations <- function(radar, year, season) {
  readRDS(murmuR_path(glue::glue(
    "processed/tracks/radar_annotated_seasons/{radar}/{radar}_{year}_{season}_rdr.RDS"
  )))
}

#' Load vpts RDS for a radar / year / season
#'
#' @inheritParams load_instantaneous_conditions
#'
#' @return A bioRad `vpts` object.
#'
#' @export
load_radar_vpts <- function(radar, year, season) {
  readRDS(murmuR_path(glue::glue("vpts/{radar}/{radar}_{year}_{season}.RDS")))
}

# ---------------------------------------------------------------------------
# Internal helpers for process_tidx
# ---------------------------------------------------------------------------

#' @keywords internal
calculate_flight_conditions <- function(conditions, i, birds = NULL) {
  if (is.null(birds)) {
    fl <- conditions[tidx == i]
  } else {
    fl <- conditions[bird %in% birds[, bird] & tidx <= i]
    fl <- fl[, .SD[2:.N], by = bird]
  }
  cond_cols <- setdiff(names(fl), c("bird", "tidx", "migration"))
  means <- as.list(fl[, lapply(.SD, mean, na.rm = TRUE), .SDcols = cond_cols])
  stats::setNames(means, paste0("fl_", names(means)))
}

#' @keywords internal
calculate_stopover_conditions <- function(conditions, i, birds = NULL) {
  if (is.null(birds)) {
    stp <- conditions[tidx == i]
  } else {
    stp <- conditions[bird %in% birds[, bird]]
  }
  cond_cols <- setdiff(names(stp), c("bird", "tidx", "migration"))
  as.list(stp[, lapply(.SD, function(x) mean(x[is.finite(x)], na.rm = TRUE)),
               .SDcols = cond_cols])
}

#' @keywords internal
calculate_stopover_locations <- function(bird_tracks, i, bird_ids = NULL) {
  if (is.null(bird_ids)) {
    filtered <- bird_tracks[tidx == i]
  } else {
    filtered <- bird_tracks[bird %in% bird_ids & state == 0]
  }
  filtered[, .(
    stp_lon_mean  = mean(x),
    stp_lon_range = abs(max(x) - min(x)),
    stp_lat_mean  = mean(y),
    stp_lat_range = abs(max(y) - min(y))
  )]
}

#' Process a single time index to build a model-data row
#'
#' This is the per-time-step worker function called in parallel by
#' [run_model_data_pipeline()]. All required data objects are passed explicitly
#' (no global-variable capture).
#'
#' @param tidx_val Integer. The time-step index to process.
#' @param birds `data.table` of simulated tracks (from [simulated_birds()]).
#' @param conditions_migrating `data.table` of instantaneous conditions for
#'   migrating birds.
#' @param conditions_non_migrating `data.table` of instantaneous conditions for
#'   non-migrating birds.
#' @param conditions_stopover_migrating `data.table` of stopover conditions for
#'   migrating birds.
#' @param conditions_stopover_non_migrating `data.table` of stopover conditions
#'   for non-migrating birds.
#' @param sims Logical. If `FALSE`, the bird count is forced to 0 (useful for
#'   the `_nosims` dataset). Defaults to `TRUE`.
#'
#' @return A single-row `data.table` for the given time step.
#'
#' @keywords internal
process_tidx <- function(
  tidx_val,
  birds,
  conditions_migrating,
  conditions_non_migrating,
  conditions_stopover_migrating,
  conditions_stopover_non_migrating,
  sims = TRUE
) {
  birds_over_radar <- birds[state == 1 & radar == TRUE & tidx == tidx_val]
  nr_birds         <- if (sims) nrow(birds_over_radar) else 0L
  row_data         <- data.table::data.table(tidx = tidx_val, nr_birds = nr_birds)

  add_cols <- function(means) {
    for (col in names(means)) row_data[, (col) := means[[col]]]
  }

  if (nr_birds > 0L) {
    add_cols(calculate_flight_conditions(conditions_migrating, tidx_val, birds_over_radar))
    add_cols(calculate_stopover_conditions(conditions_stopover_migrating, tidx_val,
                                           birds_over_radar))
    add_cols(calculate_stopover_locations(birds, tidx_val, birds_over_radar[, bird]))
  } else {
    add_cols(calculate_flight_conditions(conditions_non_migrating, tidx_val))
    add_cols(calculate_stopover_conditions(conditions_stopover_non_migrating, tidx_val))
    add_cols(calculate_stopover_locations(birds, tidx_val))
  }

  row_data
}

#' Interpolate an hourly data.table to 5-minute resolution
#'
#' Linear interpolation for all numeric columns; nearest-value carry-forward
#' for non-numeric columns. A new `interpolated` logical column marks
#' synthesised rows.
#'
#' @param dt A `data.table` with columns `datetime`, `tidx`, and any number of
#'   numeric or character columns.
#'
#' @return A `data.table` at 5-minute resolution.
#'
#' @keywords internal
interpolate_to_5min <- function(dt) {
  dt_orig  <- data.table::copy(dt)
  min_time <- min(dt$datetime)
  max_time <- max(dt$datetime)
  time_seq <- seq(from = min_time, to = max_time, by = "5 min")

  dt_5min  <- data.table::data.table(datetime = time_seq)
  dt_5min[, tidx := seq_len(.N)]

  intervals        <- findInterval(as.numeric(dt_5min$datetime), as.numeric(dt$datetime))
  dt_5min[, tidx_orig := dt$tidx[pmax(intervals, 1)]]

  exact        <- dt_5min$datetime %in% dt$datetime
  match_idx    <- match(dt_5min$datetime[exact], dt$datetime)
  dt_5min$tidx_orig[exact] <- dt$tidx[match_idx]

  cols_to_interp <- setdiff(names(dt), c("tidx", "datetime", "yday"))

  dt_5min[, yday := dt$yday[findInterval(as.numeric(datetime), as.numeric(dt$datetime))]]

  for (col in cols_to_interp) {
    if (is.numeric(dt[[col]])) {
      dt_5min[[col]] <- stats::approx(
        x = as.numeric(dt$datetime), y = dt[[col]],
        xout = as.numeric(dt_5min$datetime), method = "linear"
      )$y
    } else {
      dt_5min[[col]] <- dt[[col]][findInterval(
        as.numeric(dt_5min$datetime), as.numeric(dt$datetime)
      )]
    }
  }

  dt_5min[, interpolated := TRUE]
  dt_5min[datetime %in% dt$datetime, interpolated := FALSE]
  dt_5min
}

#' Interpolate radar profile data to 5-minute resolution
#'
#' Same as [interpolate_to_5min()] but operates height-by-height.
#'
#' @param rdr A `data.table` with columns `datetime`, `height`, and numeric
#'   profile variables.
#'
#' @return A `data.table` at 5-minute resolution, sorted by `datetime` and
#'   `height`, keyed on `datetime`.
#'
#' @keywords internal
interpolate_radar_to_5min <- function(rdr) {
  heights  <- unique(rdr$height)
  min_time <- min(rdr$datetime)
  max_time <- max(rdr$datetime)
  time_seq <- seq(from = min_time, to = max_time, by = "5 min")

  result_list <- lapply(heights, function(h) {
    hdata  <- rdr[height == h]
    dt_5m  <- data.table::data.table(datetime = time_seq, height = h)
    dt_5m[, interpolated := !(datetime %in% hdata$datetime)]

    for (col in setdiff(names(hdata), c("datetime", "height"))) {
      if (is.numeric(hdata[[col]])) {
        dt_5m[[col]] <- stats::approx(
          x = as.numeric(hdata$datetime), y = hdata[[col]],
          xout = as.numeric(dt_5m$datetime), method = "linear"
        )$y
      } else {
        dt_5m[[col]] <- hdata[[col]][findInterval(
          as.numeric(dt_5m$datetime), as.numeric(hdata$datetime)
        )]
      }
    }
    dt_5m
  })

  result <- data.table::rbindlist(result_list)
  data.table::setorder(result, datetime, height)
  data.table::setkeyv(result, "datetime")
  result
}

#' Assign day / night numbers to a time series
#'
#' Uses `solar_elev` (solar elevation, radians) to determine transitions
#' between day and night, then assigns sequential `day_num` and `night_num`
#' integer IDs to each period.
#'
#' @param dt A `data.table` with columns `datetime` and `solar_elev`.
#'
#' @return `dt` with added integer columns `day_num` and `night_num`.
#'
#' @keywords internal
add_day_night_numbering <- function(dt) {
  data.table::setorderv(dt, "datetime")
  dt[, is_day     := solar_elev > 0]
  dt[, transition := is_day != data.table::shift(is_day, 1, fill = is_day[1])]
  dt[, group_id   := cumsum(transition)]
  dt[is_day  == TRUE,  day_num   := .GRP, by = group_id]
  dt[is_day  == FALSE, night_num := .GRP, by = group_id]
  dt[is.na(day_num),   day_num   := 0L]
  dt[is.na(night_num), night_num := 0L]
  dt[, c("is_day", "transition", "group_id") := NULL]
  dt
}

#' Calculate per-night and per-day migration proportion metrics
#'
#' For the `height == 0` rows (ground-level VID), computes proportional
#' contributions and ranks nights/days by VID and MTR.
#'
#' @param dt A `data.table` with columns `datetime`, `height`, `vid`, `mtr`,
#'   `day_num`, and `night_num`.
#'
#' @return A `data.frame` with columns `datetime`, `prop_vid`, `prop_mtr`,
#'   `period_vid`, `period_mtr`, `period_rank_vid`, `period_rank_mtr`.
#'
#' @keywords internal
calculate_night_metrics <- function(dt) {
  base <- dplyr::filter(dt, height == 0) |>
    dplyr::select(datetime, vid, mtr, day_num, night_num) |>
    dplyr::mutate(
      day_night     = dplyr::if_else(night_num > 0, "night", "day"),
      period_number = dplyr::if_else(day_night == "night", night_num, day_num)
    ) |>
    dplyr::group_by(day_night, .drop = FALSE) |>
    dplyr::mutate(
      prop_vid = vid / sum(vid, na.rm = TRUE),
      prop_mtr = mtr / sum(mtr, na.rm = TRUE)
    ) |>
    dplyr::group_by(day_night, period_number) |>
    dplyr::mutate(
      period_vid = sum(prop_vid, na.rm = TRUE),
      period_mtr = sum(prop_mtr, na.rm = TRUE)
    ) |>
    dplyr::ungroup()

  ranks <- base |>
    dplyr::distinct(day_night, period_number, period_vid, period_mtr) |>
    dplyr::group_by(day_night) |>
    dplyr::mutate(
      period_rank_vid = rank(-period_vid, ties.method = "min"),
      period_rank_mtr = rank(-period_mtr, ties.method = "min")
    ) |>
    dplyr::select(day_night, period_number, period_rank_vid, period_rank_mtr)

  base |>
    dplyr::left_join(ranks, by = c("day_night", "period_number")) |>
    dplyr::select(datetime, prop_vid, prop_mtr, period_vid, period_mtr,
                  period_rank_vid, period_rank_mtr)
}

#' Write model-data in both RDS and Parquet formats
#'
#' Applies a standard set of filters and writes the resulting data as parquet
#' (and optionally RDS) files. Always writes the `_3km_noninterpolated` variant;
#' optionally writes the full, `_noninterp`, and `_3km` variants when
#' `quickrun = FALSE`.
#'
#' @param final_data A `data.table` / `data.frame` of model data.
#' @param file_out Character string. Base output path (`.parquet` extension).
#' @param quickrun Logical. If `TRUE`, only the `_3km_noninterpolated` file is
#'   written. Defaults to `FALSE`.
#'
#' @return A list of status strings (invisibly).
#'
#' @export
write_model_data <- function(final_data, file_out, quickrun = FALSE) {
  write_fn <- function(data, path, type) {
    message(glue::glue("Writing {type} to {path}"))
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (type == "RDS") {
      saveRDS(data, path)
    } else {
      parquet_path <- stringr::str_replace(path, "\\.RDS$", ".parquet")
      tmp          <- tempfile(fileext = ".parquet")
      nanoparquet::write_parquet(data, tmp)
      file.rename(tmp, parquet_path)
    }
  }

  jobs <- list()

  base_night <- dplyr::filter(final_data, !is.na(dens), solar_elev <= 0)
  base_ni    <- dplyr::filter(base_night, !interpolated)
  base_3km   <- dplyr::filter(base_night, height < 3050)
  base_3ni   <- dplyr::filter(base_3km,   !interpolated)

  if (!quickrun) {
    jobs <- c(jobs,
      list(list(data = base_night, path = file_out,                                         type = "RDS")),
      list(list(data = base_night, path = file_out,                                         type = "parquet")),
      list(list(data = base_ni,    path = stringr::str_replace(file_out, "\\.parquet$", "_noninterp.parquet"), type = "RDS")),
      list(list(data = base_ni,    path = stringr::str_replace(file_out, "\\.parquet$", "_noninterp.parquet"), type = "parquet")),
      list(list(data = base_3km,   path = stringr::str_replace(file_out, "\\.parquet$", "_3km.parquet"),       type = "RDS")),
      list(list(data = base_3km,   path = stringr::str_replace(file_out, "\\.parquet$", "_3km.parquet"),       type = "parquet"))
    )
  }

  path_3ni <- stringr::str_replace(file_out, "\\.parquet$", "_3km_noninterpolated.parquet")
  jobs <- c(jobs,
    list(list(data = base_3ni, path = path_3ni, type = "RDS")),
    list(list(data = base_3ni, path = path_3ni, type = "parquet"))
  )

  results <- future.apply::future_lapply(jobs, function(j) {
    write_fn(j$data, j$path, j$type)
    glue::glue("Wrote {j$type}: {j$path}")
  }, future.seed = TRUE)

  invisible(results)
}
