#' Run the IBM simulation pipeline
#'
#' For each combination of `years` x `seasons` x cohorts (from [bird_routes]),
#' runs [run_ibm()] using available ERA5 pressure-level wind files and saves
#' the resulting tracks as chunked RDS files in the format expected by
#' [run_track_processing_pipeline()].
#'
#' Months for which ERA5 files are missing are silently skipped, so the
#' function works correctly even when only a subset of season months is
#' available (e.g. a limited sample dataset covering August-September only).
#'
#' @param years Integer vector of years to simulate.
#' @param seasons Character vector of seasons. Defaults to
#'   `c("autumn", "spring")`.
#' @param nbirds Integer. Number of birds per simulation replicate.
#'   Defaults to `100L`.
#' @param nsims Integer. Number of simulation replicates per cohort per year.
#'   Defaults to `5L`.
#' @param overwrite Logical. Re-run and overwrite existing chunk files if
#'   `TRUE`. Defaults to `FALSE`.
#' @param ... Additional arguments forwarded to [run_ibm()] (e.g.
#'   `randomseed`, `verbose`).
#'
#' @return Invisibly, a character vector of written chunk file paths.
#'
#' @export
run_ibm_pipeline <- function(
  years,
  seasons   = c("autumn", "spring"),
  nbirds    = 100L,
  nsims     = 5L,
  overwrite = FALSE,
  ...
) {
  # Build flat list of all (year x season x cohort) jobs to enable parallel dispatch
  jobs <- list()
  for (year in years) {
    for (season in seasons) {
      for (cohort_name in names(bird_routes[[season]])) {
        cohort            <- bird_routes[[season]][[cohort_name]]
        cohort$name       <- cohort_name
        cohort$season     <- season
        cohort$target_lat <- cohort$target_pos$target_lat
        cohort$target_lon <- cohort$target_pos$target_lon
        heading           <- cohort$endogenous_heading

        chunk_file <- murmuR_path(glue::glue(
          "processed/tracks/chunked/{year}/chunk_{season}_1_{heading}.RDS"
        ))

        if (file.exists(chunk_file) && !overwrite) {
          message(glue::glue("Skipping existing chunk: {basename(chunk_file)}"))
          next
        }

        era5_files <- murmuR_path(glue::glue(
          "ecmwf-era5-pressurelevels/{year}",
          "/{year}{sprintf('%02d', months_seasons[[season]])}.nc"
        ))
        era5_files <- era5_files[file.exists(era5_files)]

        if (length(era5_files) == 0L) {
          message(glue::glue(
            "No ERA5 pressure-level files found for {year} {season} -- skipping"
          ))
          next
        }

        jobs <- c(jobs, list(list(
          year        = year,
          season      = season,
          cohort_name = cohort_name,
          cohort      = cohort,
          era5_files  = era5_files,
          chunk_file  = chunk_file
        )))
      }
    }
  }

  if (length(jobs) == 0L) {
    return(invisible(character(0)))
  }

  run_job <- function(job, nbirds, nsims, ...) {
    message(glue::glue(
      "IBM simulation: {job$year} {job$season} {job$cohort_name} ",
      "({nbirds} birds x {nsims} sims, ",
      "{length(job$era5_files)}/{length(months_seasons[[job$season]])} ERA5 months)"
    ))

    tracks <- run_ibm(
      era5_files   = job$era5_files,
      cohort       = job$cohort,
      nbirds       = nbirds,
      nsims        = nsims,
      groundspeeds = TRUE,
      directions   = TRUE,
      ...
    )

    dir.create(dirname(job$chunk_file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(tracks, job$chunk_file)
    message(glue::glue(
      "  -> {nrow(tracks)} track rows -> {basename(job$chunk_file)}"
    ))
    job$chunk_file
  }

  progressr::with_progress({
    p <- progressr::progressor(length(jobs))
    written <- future.apply::future_lapply(jobs, function(job) {
      result <- run_job(job, nbirds = nbirds, nsims = nsims, ...)
      p()
      result
    }, future.seed = TRUE)
  })

  invisible(unlist(written))
}


#' Run the track processing pipeline
#'
#' For each combination of `radars` x `years` x `seasons`, intersects the
#' chunked simulation tracks with the radar catchment area and wedge buffer,
#' applies [filter_relevant_tracks()], and saves the results. Also aggregates
#' per-chunk files into season-level RDS files (including non-migrating
#' variants).
#'
#' @param radars Character vector of radar codes. Defaults to
#'   `names(radars_named)`.
#' @param years Integer vector of years.
#' @param seasons Character vector of seasons. Defaults to
#'   `c("autumn", "spring")`.
#' @param overwrite Logical. Re-process existing files if `TRUE`.
#'   Defaults to `FALSE`.
#'
#' @return Invisibly, a nested list of output file paths.
#'
#' @export
run_track_processing_pipeline <- function(
  radars   = names(radars_named),
  years,
  seasons  = c("autumn", "spring"),
  overwrite = FALSE
) {
  all_results <- list()

  for (radar_code in radars) {
    radar_info <- radars_named[[radar_code]]
    lon        <- radar_info$lon
    lat        <- radar_info$lat

    for (year in years) {
      for (season in seasons) {
        message(glue::glue("Track processing: {radar_code} {year} {season}"))

        chunk_files <- Sys.glob(murmuR_path(glue::glue(
          "processed/tracks/chunked/{year}/chunk_{season}_*.RDS"
        )))
        if (length(chunk_files) == 0L) {
          message("  No chunk files found -- skipping")
          next
        }

        out_dir <- murmuR_path(glue::glue("processed/tracks/radar_chunks/{radar_code}/{year}"))
        dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

        # Build radar catchment and wedge geometries
        radar_pt  <- sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326)
        radar_buf <- radar_pt |>
          sf::st_transform(3857) |>
          sf::st_buffer(radar_dist) |>
          sf::st_transform(4326)

        wedge_dir <- if (season == "autumn") 40 else 220
        wedge     <- buffer_wedge(
          sf::st_as_sf(data.frame(geometry = radar_pt)),
          radius      = 400000,
          degree      = wedge_dir,
          degree_width = 65
        )

        combined_bbox <- sf::st_bbox(sf::st_union(radar_buf, wedge))

        progressr::with_progress({
          p <- progressr::progressor(length(chunk_files))
          chunk_results <- future.apply::future_lapply(chunk_files, function(file) {
            out_file <- file.path(out_dir, basename(file))
            if (file.exists(out_file) && !overwrite) { p(); return(out_file) }

            tracks <- readRDS(file)
            # Bounding-box pre-filter
            bird_ids <- tracks[
              x >= combined_bbox["xmin"] & x <= combined_bbox["xmax"] &
              y >= combined_bbox["ymin"] & y <= combined_bbox["ymax"],
              unique(bird)
            ]
            if (length(bird_ids) == 0L) { p(); return(out_file) }

            t <- tracks[bird %in% bird_ids] |>
              sf::st_as_sf(coords = c("x", "y"), remove = FALSE, crs = 4326)

            in_radar <- as.vector(sf::st_intersects(t, radar_buf, sparse = FALSE))
            in_wedge <- as.vector(sf::st_intersects(t, wedge,     sparse = FALSE))
            t        <- data.table::as.data.table(t)
            t[, `:=`(radar = in_radar, wedge = in_wedge)]
            t[, geometry := NULL]

            birds_in_domain <- t[wedge == TRUE | radar == TRUE]

            # Save non-migrating sample (5 random birds per tidx)
            nomig_file <- sub("\\.RDS$", "_nomig.RDS", out_file)
            nomig <- birds_in_domain[, .SD[sample(.N, min(.N, 5))], by = tidx]
            saveRDS(data.table::as.data.table(nomig), nomig_file)

            if (nrow(birds_in_domain) > 0L) {
              result <- t[bird %in% unique(birds_in_domain$bird)]
              result <- filter_relevant_tracks(result)
              saveRDS(result, out_file)
            }
            p()
            out_file
          }, future.seed = TRUE)
        })

        # Aggregate chunks into season files
        for (track_type in c("regular", "nomig")) {
          suffix   <- if (track_type == "nomig") "_nomig" else ""
          file_out <- murmuR_path(glue::glue(
            "processed/tracks/radar_seasons/{radar_code}/{radar_code}_{year}_{season}{suffix}.RDS"
          ))
          if (file.exists(file_out) && !overwrite) next
          dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)

          pattern <- if (track_type == "nomig") "_nomig.RDS" else "\\.RDS$"
          src_files <- Sys.glob(file.path(out_dir, glue::glue("chunk_{season}_*.RDS")))
          if (track_type == "nomig") {
            src_files <- grep("_nomig\\.RDS$", src_files, value = TRUE)
          } else {
            src_files <- grep("_nomig\\.RDS$", src_files, invert = TRUE, value = TRUE)
          }
          if (length(src_files) == 0L) next

          all_tracks <- data.table::rbindlist(lapply(src_files, readRDS), fill = TRUE)

          if (track_type == "nomig") {
            all_tracks <- all_tracks[, .SD[sample(.N, min(.N, 50))], by = tidx]
          }

          saveRDS(all_tracks, file_out)
        }

        all_results[[glue::glue("{radar_code}_{year}_{season}")]] <- chunk_results
      }
    }
  }

  invisible(all_results)
}

#' Run the ECMWF preprocessing pipeline
#'
#' For each year x window x function combination, computes rolling-window
#' aggregations over the ERA5 single-level files and saves the results as RDS
#' files. Wraps [stars::st_apply()] with the window functions from `ecmwf.R`.
#'
#' @param years Integer vector of years.
#' @param seasons Character vector of seasons. Defaults to
#'   `c("autumn", "spring")`.
#' @param windows Integer vector of window sizes. Defaults to [ecmwf_windows].
#' @param funcs Character vector of function names. Defaults to
#'   [ecmwf_functions].
#' @param overwrite Logical. Defaults to `FALSE`.
#'
#' @return Invisibly, a list of written file paths.
#'
#' @export
run_ecmwf_preprocessing <- function(
  years,
  seasons  = c("autumn", "spring"),
  windows  = ecmwf_windows,
  funcs    = ecmwf_functions,
  overwrite = FALSE
) {
  window_fns <- list(
    sum   = sum_window,
    slope = slope_window,
    min   = min_window,
    max   = max_window,
    std   = std_window
  )

  # Build flat list of all independent (season x year x func x window) jobs.
  # Each job loads its own data so workers share nothing -- fully embarrassingly
  # parallel with no nested-future issues.
  jobs <- list()
  for (season in seasons) {
    mons          <- months_seasons[[season]]
    mons_expanded <- c(min(mons) - 1L, mons)
    for (year in years) {
      sl_files <- murmuR_path(glue::glue(
        "ecmwf-era5-singlelevels/{year}/{year}{sprintf('%02d', mons_expanded)}.nc"
      ))
      sl_files <- sl_files[file.exists(sl_files)]
      if (length(sl_files) == 0L) {
        message(glue::glue("ECMWF preprocessing: {year} {season} -- no SL files, skipping"))
        next
      }
      for (func in funcs) {
        for (window in windows) {
          # Use the first season month as a completion sentinel: if its output
          # file exists the job was already run (months with no data are not
          # saved, so checking all() would always fail for partial datasets).
          first_out <- murmuR_path(glue::glue(
            "processed/ecmwf-era5-singlelevels/ecmwf-era5-singlelevels-{func}",
            "/{year}/{year}{sprintf('%02d', min(mons))}_{window}hrs.RDS"
          ))
          if (file.exists(first_out) && !overwrite) next
          jobs <- c(jobs, list(list(
            season    = season,
            year      = year,
            func      = func,
            window    = window,
            mons      = mons,
            sl_files  = sl_files
          )))
        }
      }
    }
  }

  if (length(jobs) == 0L) return(invisible(list()))

  run_job <- function(job) {
    season <- job$season; year <- job$year
    func   <- job$func;   window <- job$window
    mons   <- job$mons

    message(glue::glue("  ECMWF {year} {season}: {func} window={window}h"))

    ecmwf_sl <- stars::read_stars(job$sl_files, along = 3)

    # Standardise time dim name and decode to POSIXct (read_stars may return
    # integer indices for both old 'time' and new 'valid_time' ERA5 formats).
    time_dim_name <- if ("valid_time" %in% names(stars::st_dimensions(ecmwf_sl))) {
      "valid_time"
    } else {
      "time"
    }
    if (time_dim_name != "time") {
      ecmwf_sl <- stars::st_set_dimensions(ecmwf_sl, time_dim_name, names = "time")
    }
    if (!inherits(stars::st_get_dimension_values(ecmwf_sl, "time"), "POSIXct")) {
      posix_times <- do.call(c, lapply(job$sl_files, function(f) {
        nc <- ncdf4::nc_open(f)
        on.exit(ncdf4::nc_close(nc))
        timenames <- c("time", "valid_time")
        timename  <- timenames[timenames %in% names(nc$dim)][[1L]]
        as.POSIXct(
          units::as_units(nc$dim[[timename]]$vals, nc$dim[[timename]]$units),
          tz = "UTC"
        )
      }))
      ecmwf_sl <- stars::st_set_dimensions(ecmwf_sl, "time", values = posix_times)
    }

    ecmwf_sl <- dplyr::filter(
      ecmwf_sl,
      time >= as.POSIXct(
        glue::glue("{year}-{sprintf('%02d', min(mons))}-01"), tz = "UTC"
      ) - lubridate::hours(max(ecmwf_windows)) - 1
    )

    wfn <- window_fns[[func]]
    processed <- stars::st_apply(
      ecmwf_sl[, , , ],
      MARGIN   = c("x", "y"),
      FUN      = wfn,
      windowsize = window,
      FUTURE   = FALSE,
      PROGRESS = FALSE,
      rename   = FALSE,
      keep     = TRUE
    )
    processed <- stars::st_set_dimensions(
      processed, "time",
      values = stars::st_get_dimension_values(processed, "time") +
               lubridate::hours(1)
    )

    written <- character(0)
    for (m in mons) {
      month_slice <- dplyr::filter(processed, lubridate::month(time) == m)
      # Skip months with no data (e.g. Nov/Oct when only Aug-Sep files exist)
      n_times <- length(stars::st_get_dimension_values(month_slice, "time"))
      if (n_times == 0L) next
      out_file    <- murmuR_path(glue::glue(
        "processed/ecmwf-era5-singlelevels/ecmwf-era5-singlelevels-{func}",
        "/{year}/{year}{sprintf('%02d', m)}_{window}hrs.RDS"
      ))
      dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
      saveRDS(month_slice, out_file)
      written <- c(written, out_file)
    }
    written
  }

  progressr::with_progress({
    p <- progressr::progressor(length(jobs))
    results <- future.apply::future_lapply(jobs, function(job) {
      out <- run_job(job)
      p()
      out
    }, future.seed = TRUE)
  })

  invisible(unlist(results))
}

#' Run the vpts loading pipeline
#'
#' Convenience wrapper around [load_vpts()] for multiple radars.
#'
#' @param radars Character vector of radar codes.
#' @param years Integer vector of years.
#' @param seasons Character vector of seasons.
#' @param overwrite Logical. Defaults to `FALSE`.
#'
#' @return Invisibly, a list of written file paths.
#'
#' @export
run_vpts_pipeline <- function(
  radars   = names(radars_named),
  years,
  seasons  = c("autumn", "spring"),
  overwrite = FALSE
) {
  results <- lapply(radars, function(r) {
    load_vpts(r, years = years, seasons = seasons, overwrite = overwrite)
  })
  invisible(results)
}

#' Run the annotation pipeline
#'
#' Iterates over all combinations of `radars` x `years` x `seasons` x `months`
#' x annotation types and calls the relevant annotation function. After all
#' months are done, aggregates per-month files into season-level RDS files.
#'
#' @param radars Character vector of radar codes.
#' @param years Integer vector of years.
#' @param seasons Character vector of seasons.
#' @param windows Integer vector of ECMWF window sizes. Defaults to
#'   [ecmwf_windows].
#' @param funcs Character vector of window function names. Defaults to
#'   [ecmwf_functions].
#'
#' @return Invisibly `NULL`.
#'
#' @export
run_annotation_pipeline <- function(
  radars   = names(radars_named),
  years,
  seasons  = c("autumn", "spring"),
  windows  = ecmwf_windows,
  funcs    = ecmwf_functions
) {
  annotation_types <- c("sl_windowed", "sl_instant", "pl_instant", "sl_lsm", "rdr", "phenol")
  track_types      <- c("regular", "nomig")

  for (annotation_type in annotation_types) {
    for (track_type in track_types) {
      for (radar in radars) {
        for (year in years) {
          for (season in seasons) {
            for (month in months_seasons[[season]]) {
              suffix       <- if (track_type == "nomig") "_nomig" else ""
              base_path    <- murmuR_path(glue::glue("processed/tracks/radar_annotated/{radar}"))
              file_out     <- file.path(base_path, glue::glue(
                "{radar}_{year}_{season}_{month}_{annotation_type}{suffix}.RDS"
              ))
              if (file.exists(file_out)) next
              dir.create(base_path, recursive = TRUE, showWarnings = FALSE)

              message(glue::glue(
                "Annotating [{annotation_type}] {track_type}: {radar} {year} {season} {month}"
              ))

              tryCatch({
                if (!annotation_type %in% c("rdr", "phenol")) {
                  input_file <- murmuR_path(glue::glue(
                    "processed/tracks/radar_seasons/{radar}/{radar}_{year}_{season}{suffix}.RDS"
                  ))
                  tracks <- readRDS(input_file)

                  # Annotate datetimes
                  startmonth <- min(months_seasons[[season]])
                  endmonth   <- max(months_seasons[[season]])
                  dts        <- seq.POSIXt(
                    from = as.POSIXct(glue::glue("{year}-{startmonth}-01"), tz = "UTC"),
                    to   = as.POSIXct(glue::glue("{year}-{endmonth + 1}-01"), tz = "UTC") -
                             lubridate::hours(1),
                    by   = "1 hour"
                  )
                  datetime_map <- data.table::data.table(tidx = seq_along(dts), datetime = dts)
                  data.table::setkey(datetime_map, tidx)
                  tracks <- merge(tracks, datetime_map, by = "tidx", all.x = TRUE)
                }

                # Filter tracks to the relevant month for per-month annotations.
                # sl_windowed already filters internally, but sl_instant,
                # pl_instant, and sl_lsm would otherwise annotate the full
                # season's tracks against one month's ERA5 data, producing
                # duplicates when months are aggregated into season files.
                tracks_month <- if (!annotation_type %in% c("sl_windowed", "rdr", "phenol")) {
                  tracks[lubridate::month(datetime) == month]
                } else {
                  tracks
                }

                # Helper: strip sf geometry and non-annotation columns from
                # annotate_ecmwf_inst output (which returns a full sf object).
                # Keep only tidx, bird, and inst_* columns to match ibm-ml format.
                strip_inst <- function(ann) {
                  dt <- data.table::as.data.table(ann)
                  keep <- c("tidx", "bird", grep("^inst_", names(dt), value = TRUE))
                  dt[, ..keep]
                }

                switch(
                  annotation_type,
                  "sl_windowed" = saveRDS(
                    annotate_ecmwf_windowed(tracks_month, year, month, windows, funcs),
                    file_out
                  ),
                  "sl_instant"  = saveRDS(
                    strip_inst(annotate_ecmwf_inst(tracks_month,
                      era5_files = Sys.glob(murmuR_path(glue::glue(
                        "ecmwf-era5-singlelevels/{year}/{year}{sprintf('%02d', month)}.nc"
                      ))))),
                    file_out
                  ),
                  "pl_instant"  = saveRDS(
                    strip_inst(annotate_ecmwf_inst(tracks_month,
                      era5_files = Sys.glob(murmuR_path(glue::glue(
                        "ecmwf-era5-pressurelevels/{year}/{year}{sprintf('%02d', month)}*.nc"
                      ))))),
                    file_out
                  ),
                  "sl_lsm"      = saveRDS(annotate_lsm(tracks_month, year, month), file_out),
                  "rdr"         = saveRDS(annotate_radar_vpts(radar, year, month), file_out),
                  "phenol"      = saveRDS(annotate_phenology(radar, year, month), file_out)
                )
              }, error = function(e) {
                message(glue::glue("ERROR: {e$message}"))
              })
            }

            # Aggregate months -> season
            season_out <- murmuR_path(glue::glue(
              "processed/tracks/radar_annotated_seasons/{radar}",
              "/{radar}_{year}_{season}_{annotation_type}{suffix}.RDS"
            ))
            if (file.exists(season_out)) next
            suffix2 <- if (track_type == "nomig") "_nomig" else ""
            month_files <- Sys.glob(murmuR_path(glue::glue(
              "processed/tracks/radar_annotated/{radar}",
              "/{radar}_{year}_{season}_*_{annotation_type}{suffix2}.RDS"
            )))
            if (length(month_files) == 0L) next

            annotations <- data.table::rbindlist(lapply(month_files, readRDS))
            if (nrow(annotations) == 0L) next

            if (annotation_type %in% c("sl_windowed", "sl_instant", "pl_instant", "sl_lsm")) {
              data.table::setkeyv(annotations, c("tidx", "bird"))
            } else if (annotation_type == "phenol") {
              data.table::setkeyv(annotations, "tidx")
            } else {
              annotations <- data.table::as.data.table(annotations)
              data.table::setkeyv(annotations, "datetime")
            }
            dir.create(dirname(season_out), recursive = TRUE, showWarnings = FALSE)
            saveRDS(annotations, season_out)
          }
        }
      }
    }
  }

  invisible(NULL)
}

#' Run the full model-data assembly pipeline
#'
#' For each combination of `radars` x `years` x `seasons`, loads all
#' annotation layers, runs [process_tidx()] in parallel, interpolates to
#' 5-minute resolution, merges with vpts, and writes model-data parquet files.
#'
#' @param radars Character vector of radar codes.
#' @param years Integer vector of years.
#' @param seasons Character vector of seasons.
#' @param use_sims Logical vector of length 1 or 2. If `TRUE`, simulated birds
#'   are used. If `c(TRUE, FALSE)`, both versions are produced. Defaults to
#'   `c(TRUE, FALSE)`.
#' @param quickrun Logical. If `TRUE`, only the `_3km_noninterpolated` variant
#'   is written. Defaults to `FALSE`.
#' @param workers Integer. Number of parallel workers. Each worker receives a
#'   full copy of the in-memory data objects, so fewer workers = less memory.
#'   Use `1L` for fully sequential processing (no serialization overhead).
#'   Defaults to half the available cores.
#' @param batch_size Integer. Number of time steps to process per batch.
#'   After each batch, intermediate results are collected and garbage-collected.
#'   Smaller batches use less peak memory but have more overhead. Defaults to
#'   `500L`. Set to `Inf` to disable batching.
#'
#' @return Invisibly `NULL`.
#'
#' @export
run_model_data_pipeline <- function(
  radars     = names(radars_named),
  years,
  seasons    = c("autumn", "spring"),
  use_sims   = c(TRUE, FALSE),
  quickrun   = FALSE,
  workers    = max(1L, floor(future::availableCores() / 2)),
  batch_size = 500L
) {
  # Use multicore (fork-based) parallelism so data tables are shared across
  # workers via copy-on-write -- no serialization, no memory duplication.
  # Falls back to sequential on platforms without fork support (Windows).
  if (workers > 1L && future::supportsMulticore()) {
    old_plan <- future::plan(future::multicore, workers = workers)
  } else {
    old_plan <- future::plan(future::sequential)
  }
  on.exit(future::plan(old_plan), add = TRUE)

  # Suppress future's globals-size warning (multicore shares via COW, not copy).
  old_maxsize <- getOption("future.globals.maxSize")
  options(future.globals.maxSize = +Inf)
  on.exit(options(future.globals.maxSize = old_maxsize), add = TRUE)

  message(glue::glue(
    "Model data pipeline: {workers} worker(s), batch_size = {batch_size}"
  ))
  for (radar in radars) {
    for (year in years) {
      for (season in seasons) {
        # Determine which use_sims variants still need output files
        sims_todo <- vapply(use_sims, function(usesims) {
          file_out <- murmuR_path(glue::glue(
            "processed/model_data/{radar}/{radar}_{year}_{season}.parquet"
          ))
          if (!usesims) {
            file_out <- stringr::str_replace(file_out, "\\.parquet$", "_nosims.parquet")
          }
          !file.exists(file_out)
        }, logical(1))

        if (!any(sims_todo)) next

        message(glue::glue("Loading data: {radar} {year} {season}"))

        # Load shared data once per radar/year/season
        birds  <- simulated_birds(radar, year, season)
        phenol <- load_phenology(radar, year, season)

        cond_mig       <- load_instantaneous_conditions(radar, year, season)
        cond_nomig     <- load_instantaneous_conditions(radar, year, season, nomig = TRUE)
        cond_stp_mig   <- load_stopover_conditions(radar, year, season)
        cond_stp_nomig <- load_stopover_conditions(radar, year, season, nomig = TRUE)

        # Load and prepare vpts data, then free the raw vpts object
        vpts_orig <- load_radar_vpts(radar, year, season)
        vpi       <- bioRad::integrate_profile(vpts_orig) |>
          as.data.frame() |>
          dplyr::select(datetime, mtr, mt, vid) |>
          data.table::as.data.table()
        data.table::setkey(vpi, datetime)

        vpts_dt <- vpts_orig |>
          as.data.frame() |>
          dplyr::select(datetime, height, dens) |>
          dplyr::mutate(year = lubridate::year(datetime)) |>
          data.table::as.data.table()
        data.table::setkey(vpts_dt, datetime, height)
        rm(vpts_orig)

        # Interpolate radar data once (same for all use_sims variants)
        cond_radar <- load_radar_annotations(radar, year, season)
        cond_radar <- interpolate_radar_to_5min(cond_radar)
        data.table::setkeyv(cond_radar, c("datetime", "height"))

        unique_tidx <- unique(birds$tidx)

        for (usesims in use_sims[sims_todo]) {
          file_out <- murmuR_path(glue::glue(
            "processed/model_data/{radar}/{radar}_{year}_{season}.parquet"
          ))
          if (!usesims) {
            file_out <- stringr::str_replace(file_out, "\\.parquet$", "_nosims.parquet")
          }

          message(glue::glue("Model data: {radar} {year} {season} sims={usesims}"))

          # Process time steps in batches to limit peak memory.
          # Each batch dispatches to workers, then results are collected and
          # intermediate state is freed before the next batch.
          bs <- min(batch_size, length(unique_tidx))
          batches <- split(unique_tidx, ceiling(seq_along(unique_tidx) / bs))
          n_batches <- length(batches)
          result_parts <- vector("list", n_batches)

          message(glue::glue(
            "  {length(unique_tidx)} time steps in {n_batches} batch(es)"
          ))

          # Use future.chunk.size to bundle iterations per worker, so globals
          # are serialized once per chunk rather than once per tidx value.
          chunk_sz <- if (workers > 1L) max(1L, ceiling(bs / workers)) else NULL

          progressr::with_progress({
            p <- progressr::progressor(length(unique_tidx))
            for (b_idx in seq_len(n_batches)) {
              batch <- batches[[b_idx]]
              result_parts[[b_idx]] <- future.apply::future_lapply(
                batch,
                function(tidx_val) {
                  out <- process_tidx(
                    tidx_val,
                    birds                             = birds,
                    conditions_migrating              = cond_mig,
                    conditions_non_migrating          = cond_nomig,
                    conditions_stopover_migrating     = cond_stp_mig,
                    conditions_stopover_non_migrating = cond_stp_nomig,
                    sims = usesims
                  )
                  p()
                  out
                },
                future.seed = TRUE,
                future.chunk.size = chunk_sz
              )
              if (b_idx < n_batches) gc()
            }
          })

          result_dt <- data.table::rbindlist(
            unlist(result_parts, recursive = FALSE), fill = TRUE
          )
          rm(result_parts)
          data.table::setorder(result_dt, tidx)
          result_dt <- merge(phenol, result_dt)
          result_dt <- interpolate_to_5min(result_dt)
          data.table::setkey(result_dt, datetime)
          result_dt <- add_day_night_numbering(result_dt)

          merged     <- vpts_dt[vpi, on = "datetime"]
          merged     <- merged[cond_radar, on = c("datetime", "height")]
          final_data <- merged[result_dt, on = "datetime"]
          rm(merged, result_dt)

          night_metrics <- calculate_night_metrics(final_data)
          final_data    <- final_data[night_metrics, on = "datetime"]
          rm(night_metrics)
          final_data[, i.interpolated := NULL]

          dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)
          write_model_data(final_data, file_out, quickrun = quickrun)
          rm(final_data)
          gc()
        }

        # Free all shared data before moving to next year/season
        rm(birds, phenol, cond_mig, cond_nomig, cond_stp_mig, cond_stp_nomig,
           cond_radar, vpi, vpts_dt, unique_tidx)
        gc()
      }
    }
  }

  invisible(NULL)
}
