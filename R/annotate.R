#' Annotate tracks with instantaneous ECMWF (ERA5) variables
#'
#' This function extracts **instantaneous meteorological variables** from
#' ERA5 pressure-level NetCDF files along a spatio-temporal track. For each
#' track location, values are spatially extracted and linearly interpolated
#' in time to match the track's timestamps.
#'
#' @param tracks A `data.frame` or `sf` object containing at least the columns:
#'   - `x`: Longitude in decimal degrees
#'   - `y`: Latitude in decimal degrees
#'   - `datetime`: POSIXct timestamps for each track position
#'   Additional columns are preserved in the output.
#'
#' @param era5_files Character vector of file paths to ERA5 NetCDF files
#'   (pressure-level data). Files must include standard ERA5 dimensions
#'   (`longitude`, `latitude`, `level`, and `time` or `valid_time`).
#'
#' @param pressure_level Numeric (in hPa). The pressure level to subset
#'   before extraction. Defaults to `850`. If `NULL`, all levels are used
#'   and vertical profiles are computed instead (via
#'   [calc_ecmwf_vertical_profiles()]).
#'
#' @return An `sf` object with the original `tracks` columns plus additional
#'   columns containing interpolated instantaneous ECMWF variables. Extracted
#'   variable names are prefixed with `"inst_"`.
#'
#' @details
#' The function performs the following steps:
#' 1. Converts the input to an `sf` object and determines its spatial extent.
#' 2. Subsets each ERA5 NetCDF file to the track's bounding box (and optionally,
#'    the requested pressure level).
#' 3. Extracts ECMWF variable values at each spatio-temporal track position,
#'    interpolating linearly in time.
#' 4. Returns the track data with added instantaneous ECMWF variables.
#'
#' When `pressure_level` is `NULL`, the function instead computes vertical
#' profiles per timestamp (via `calc_ecmwf_vertical_profiles()`) across all ERA5
#' pressure levels.
#'
#' @export
annotate_ecmwf_inst <- function(tracks, era5_files, pressure_level = 850) {
  tracks <- tracks_as_sf(tracks)
  bbox <- bbox_from_tracks(tracks)

  if (!is.null(pressure_level)) {
    ecmwf_stars <- lapply(era5_files, read_nc_subset, bbox, pressure_level)

    # Group by matching dimension shapes
    # This is a hacky but hopefully somewhat robust way of combining different
    # generations of ERA5 NetCDF files, with varying time dimensions and units.
    # In this case it is also used to concatenate two files where only one has a
    # `z` variable
    group_by_dims <- function(stars_list) {
      # Use grid hash (spatial + level + time) as grouping key
      keys <- vapply(
        stars_list,
        function(s) {
          d <- stars::st_dimensions(s)
          paste(
            d$longitude$to, # Not needed to incorporate lat/lon
            d$latitude$to,
            d$level$values, # Nor levels, but doesn't hurt either
            d$time$to - d$time$from,
            d$time$offset,
            sep = "_"
          )
        },
        ""
      )
      split(stars_list, keys)
    }

    groups <- group_by_dims(ecmwf_stars)

    merged_groups <- lapply(groups, function(g) do.call(c, g))

    # Collect POSIXct time values before combining along "time", because
    # do.call(c, ..., along="time") strips the POSIXct class from the dimension.
    group_times <- lapply(merged_groups, function(m) {
      td <- stars::st_get_dimension_values(m, "time")
      if (inherits(td, "POSIXct")) td else NULL
    })

    ecmwf_stars <- do.call(c, c(merged_groups, along = "time"))

    # Restore POSIXct time dimension if it was stripped by the combine
    all_times_list <- purrr::compact(group_times)
    if (length(all_times_list) > 0L) {
      current_tv <- stars::st_get_dimension_values(ecmwf_stars, "time")
      if (!inherits(current_tv, "POSIXct")) {
        all_times <- do.call(c, all_times_list)
        ecmwf_stars <- stars::st_set_dimensions(ecmwf_stars, "time", values = all_times)
      }
    }

    # Make sure time dimension is always ascending (dynamic subscript to handle
    # both 3-D single-level and 4-D pressure-level stars objects)
    tvals <- stars::st_get_dimension_values(ecmwf_stars, "time")
    if (is.unsorted(tvals)) {
      ord    <- order(tvals)
      ndim   <- length(dim(ecmwf_stars))
      # Build: [x, attr_missing, dim1_missing, ..., dim(n-1)_missing, time=ord]
      sub_list <- c(
        list(ecmwf_stars),
        list(rlang::missing_arg()),
        replicate(ndim - 1L, rlang::missing_arg(), simplify = FALSE),
        list(ord)
      )
      ecmwf_stars <- do.call("[", sub_list)
    }

    annotations <- stars::st_extract(
      ecmwf_stars,
      tracks,
      time_column = "datetime",
      interpolate_time = TRUE
    )
  } else {
    # It is most practical to loop over ERA5 files and then process each file
    # in parallel chunks
    ecmwf_stars <- lapply(era5_files, function(f) {
      # Only load era5_file fully if track datetimes are present
      nc_info <- ncdf4::nc_open(f, write = FALSE)

      timenames <- c("time", "valid_time")
      timename <- timenames[which(timenames %in% names(nc_info$dim))]
      timevals <- nc_info$dim[[timename]]$vals
      timeunits <- nc_info$dim[[timename]]$units
      dts <- as.POSIXct(units::as_units(timevals, timeunits), tz = "UTC")
      # dts <- as.POSIXct(ncdf4::ncvar_get(nc_info, timename), tz = "UTC")
      ncdf4::nc_close(nc_info)

      if (!any(tracks$datetime %in% dts)) {
        return(NULL)
      }

      tidx_start <- which(min(tracks$datetime) == dts)
      tidx_end <- which(max(tracks$datetime) == dts)
      tidx_sel <- c(tidx_start, tidx_end)

      ecmwf <- read_nc_subset(
        f,
        bbox = bbox,
        pressure_level = NULL,
        tidx = tidx_sel
      )
      ecmwf
    })

    ecmwf <- purrr::compact(ecmwf_stars)
    ecmwf <- do.call("c", ecmwf)

    ecmwf <- add_geopot_height(ecmwf)
    vp_ecmwf <- calc_ecmwf_vertical_profiles(ecmwf)
    rm(ecmwf)

    annotations <- stars::st_extract(
      vp_ecmwf,
      tracks,
      time_column = "datetime",
      interpolate_time = TRUE
    )
  }

  annotations$geometry <- NULL
  annotations$datetime <- NULL
  annotations$time <- NULL

  annotations <- dplyr::rename_with(annotations, .fn = ~ paste0("inst_", .x))

  cbind(tracks, sf::st_drop_geometry(annotations))
}

#' Bounding box from tracks
#'
#' Compute the bounding box of track geometries and extends it by a small buffer
#' in degrees.
#'
#' @param tracks An `sf` object with track geometries.
#' @param buffer_deg Numeric; buffer (in degrees) to extend the bounding
#'   box in all directions. Defaults to `0.1`.
#'
#' @return An object of class `bbox` (from **sf**) with CRS set to WGS84
#'   (`EPSG:4326`).
#'
#' @details
#' The function computes the bounding box of the input geometries using
#' [sf::st_bbox()], then expands it symmetrically in longitude and latitude
#' by `buffer_deg`. The result is returned as a new `bbox` object.
#'
#' @keywords internal
bbox_from_tracks <- function(tracks, buffer_deg = 0.1) {
  bbox <- sf::st_bbox(tracks)
  bbox_extended <- c(
    bbox[1] - buffer_deg,
    bbox[2] - buffer_deg,
    bbox[3] + buffer_deg,
    bbox[4] + buffer_deg
  )
  bbox <- sf::st_bbox(bbox_extended, crs = sf::st_crs(4326))
  bbox
}

#' Find index and count for subsetting a NetCDF file using a bounding box
#' defined by longitudes and latitudes.
#'
#' @param lon_values Numeric vector of longitudes.
#' @param lat_values Numeric vector of latitudes.
#' @param bbox Numeric vector of length 4: `c(xmin, ymin, xmax, ymax)`.
#'
#' @return A list with elements `lon_start`, `lon_count`, `lat_start`, `lat_count`.
#' @details
#' Subsetting a NetCDF file requires giving a starting index and the number of
#' steps along a dimension to include from the starting index. This function
#' returns the `start` and `count` values along latitudes and longitudes for
#' this subsetting.
#'
#' @keywords internal
get_lonlat_indices <- function(lon_values, lat_values, bbox) {
  lon_indices <- which(lon_values >= bbox[1] & lon_values <= bbox[3])
  lat_indices <- which(lat_values >= bbox[2] & lat_values <= bbox[4])

  list(
    lon_start = min(lon_indices),
    lon_count = length(lon_indices),
    lat_start = min(lat_indices),
    lat_count = length(lat_indices)
  )
}

#' Build a NetCDF subset specification
#'
#' @param lon_start,lon_count,lat_start,lat_count Integers for start/count of lon/lat.
#' @param has_level Logical; does the NetCDF contain a level dimension?
#' @param pressure_level Numeric; requested level (hPa). `NULL` to keep all.
#' @param pressure_levels Numeric vector of available levels (hPa).
#'
#' @return A 2-column matrix with `start` and `count`, suitable for `stars::read_ncdf()`.
#' @keywords internal
build_ncsub <- function(
  lon_start,
  lon_count,
  lat_start,
  lat_count,
  has_level,
  pressure_level,
  pressure_levels,
  tidx_start = 1,
  tidx_end = NA
) {
  if (has_level && !is.null(pressure_level)) {
    level_index <- which(pressure_levels == pressure_level)
    cbind(
      start = c(lon_start, lat_start, level_index, tidx_start),
      count = c(lon_count, lat_count, 1, tidx_end)
    )
  } else if (has_level && is.null(pressure_level)) {
    cbind(
      start = c(lon_start, lat_start, 1, tidx_start),
      count = c(lon_count, lat_count, NA, tidx_end)
    )
  } else {
    cbind(
      start = c(lon_start, lat_start, tidx_start),
      count = c(lon_count, lat_count, tidx_end)
    )
  }
}

#' Read a spatial subset from an ERA5 NetCDF file
#'
#' This function reads a longitude/latitude subset of an ERA5 NetCDF file
#' into a `stars` object. It supports both single-level and pressure-level
#' ERA5 files, and standardizes the time and level dimension names.
#'
#' @param era5_file Character string with the path to an ERA5 NetCDF file.
#' @param bbox Numeric vector of length 4 specifying the bounding box as
#'   `c(xmin, ymin, xmax, ymax)` in longitude/latitude coordinates.
#' @param pressure_level Numeric pressure level (hPa) to extract. If `NULL`,
#'   all levels are read (for pressure-level files). Defaults to `850`.
#' @param tidx Vector of integer start and end time indexes.
#'
#' @return A `stars` object containing the subset of the ERA5 file with
#'   dimensions restricted to the specified bounding box and, if applicable,
#'   the given pressure level.
#'
#' @details
#' - The bounding box must be given in the same coordinate reference system
#'   as the ERA5 file (typically WGS84 longitude/latitude).
#' - The time dimension is standardized to `"time"` regardless of whether
#'   the file uses `"time"` or `"valid_time"`.
#' - If the file contains a vertical dimension (`level` or `pressure_level`),
#'   it is standardized to `"level"`.
#'
#' @keywords internal
read_nc_subset <- function(
  era5_file,
  bbox,
  pressure_level = 850,
  tidx = c(1, NA)
) {
  nc_info <- ncdf4::nc_open(era5_file, write = FALSE)

  lon_values <- ncdf4::ncvar_get(nc_info, "longitude")
  lat_values <- ncdf4::ncvar_get(nc_info, "latitude")

  # index calculation (pure helper)
  idx <- get_lonlat_indices(lon_values, lat_values, bbox)

  # time dimension name
  timenames <- c("time", "valid_time")
  timename <- timenames[which(timenames %in% names(nc_info$dim))]

  # level dimension name
  levelnames <- c("level", "pressure_level")
  has_level <- levelnames %in% names(nc_info$dim)
  levelname <- NULL
  if (any(has_level)) {
    levelname <- levelnames[which(has_level)]
    has_level <- TRUE
  } else {
    has_level <- FALSE
  }

  # subset specification (pure helper)
  if (has_level) {
    pressure_levels <- ncdf4::ncvar_get(nc_info, levelname)
  } else {
    pressure_levels <- NULL
  }

  ncsub <- build_ncsub(
    idx$lon_start,
    idx$lon_count,
    idx$lat_start,
    idx$lat_count,
    has_level,
    pressure_level,
    pressure_levels,
    tidx[[1]],
    tidx[[2]]
  )

  ncdf4::nc_close(nc_info)

  # read stars object
  ncs <- stars::read_ncdf(era5_file, ncsub = ncsub, proxy = FALSE)
  ncs <- stars::st_set_dimensions(ncs, which = timename, names = "time")

  if (has_level) {
    ncs <- stars::st_set_dimensions(ncs, which = levelname, names = "level")
  }

  sf::st_crs(ncs) <- 4326
  ncs <- sf::st_crop(ncs, bbox)

  return(ncs)
}

#' Convert simulation tracks to an sf object
#'
#' Takes a data.frame-like object of raw simulation tracks containing
#' longitude (`x`) and latitude (`y`) coordinates and converts it into an `sf`
#' object with a point geometry column. The original `x` and `y` columns are
#' preserved.
#'
#' @param tracks A `data.frame` (or data.table) of simulation tracks with at
#'   least the columns `x` (longitude) and `y` (latitude).
#'
#' @return An `sf` object with the same columns as `tracks` plus an `sf`
#'   geometry column of type `POINT` in WGS84 coordinates (EPSG:4326).
#'
#' @export
tracks_as_sf <- function(tracks) {
  tracks <- sf::st_as_sf(
    tracks,
    coords = c("x", "y"),
    remove = FALSE,
    crs = 4326
  )
}

#' Annotate tracks with windowed ERA5 single-level aggregations
#'
#' Extracts pre-computed rolling-window ERA5 single-level variables (sum,
#' slope, min, max, std) from RDS files created by
#' [run_ecmwf_preprocessing()] and attaches them to track locations that have
#' `state == 0` (stopovers) for the given month.
#'
#' @param tracks A `data.table` or `sf` object with at least columns `x`, `y`,
#'   `datetime`, `state`, `tidx`, and `bird`.
#' @param year Integer year.
#' @param month Integer calendar month.
#' @param windows Integer vector of window sizes in hours.
#'   Defaults to [ecmwf_windows].
#' @param functions Character vector of aggregation function names.
#'   Defaults to [ecmwf_functions].
#'
#' @return An `sf` object identical to the stopover-subset of `tracks` with
#'   additional columns named `stp_<varname>_<window>hrs_<func>`.
#'
#' @export
annotate_ecmwf_windowed <- function(
  tracks,
  year,
  month,
  windows   = ecmwf_windows,
  functions = ecmwf_functions
) {
  assertthat::assert_that(is.numeric(year), is.numeric(month))

  tracks_sf <- tracks_as_sf(tracks)
  tracks_sf <- tracks_sf[
    tracks_sf$datetime >= as.POSIXct(
      glue::glue("{year}-{sprintf('%02d', month)}-01 00:00:00"), tz = "UTC"
    ) &
    tracks_sf$datetime < as.POSIXct(
      glue::glue("{year}-{sprintf('%02d', month + 1)}-01 00:00:00"), tz = "UTC"
    ) &
    tracks_sf$state == 0,
  ]

  bbox <- bbox_from_tracks(tracks_sf, buffer_deg = 0.25)

  annotations_all <- vector("list", length(windows))

  for (wi in seq_along(windows)) {
    window <- windows[[wi]]
    anns_window <- vector("list", length(functions))

    for (fi in seq_along(functions)) {
      func <- functions[[fi]]
      rds_file <- murmuR_path(glue::glue(
        "processed/ecmwf-era5-singlelevels/ecmwf-era5-singlelevels-{func}",
        "/{year}/{year}{sprintf('%02d', month)}_{window}hrs.RDS"
      ))
      sl_windowed <- readRDS(rds_file)

      # Dimension correction for old-format files where x/y are wrong indices
      x_wrong <- seq(0.5, 120.5, by = 1)
      y_wrong <- seq(92.5, 0.5, by = -1)
      x_correct <- seq(simulation_area["xmin"], simulation_area["xmax"], by = 0.25)
      y_correct  <- seq(simulation_area["ymax"], simulation_area["ymin"], by = -0.25)

      xdim <- if ("x" %in% names(stars::st_dimensions(sl_windowed))) "x" else "longitude"
      ydim <- if ("y" %in% names(stars::st_dimensions(sl_windowed))) "y" else "latitude"

      xd <- stars::st_get_dimension_values(sl_windowed, xdim)
      yd <- stars::st_get_dimension_values(sl_windowed, ydim)

      if (isTRUE(all.equal(x_wrong, xd)) && isTRUE(all.equal(y_wrong, yd))) {
        sl_windowed <- stars::st_set_dimensions(sl_windowed, xdim, values = x_correct)
        sl_windowed <- stars::st_set_dimensions(sl_windowed, ydim, values = y_correct)
      }

      sf::st_crs(sl_windowed) <- 4326
      sl_windowed <- sf::st_crop(sl_windowed, bbox)

      ann <- split(tracks_sf, lubridate::week(tracks_sf$datetime))
      ann <- lapply(ann, function(x) {
        as.data.frame(stars::st_extract(sl_windowed, at = x,
                                        time_column = "datetime",
                                        interpolate_time = FALSE))
      })
      ann <- dplyr::bind_rows(ann)
      ann <- sf::st_as_sf(ann)
      ann <- dplyr::rename_with(ann,
        .fn = ~ paste0(.x, "_", window, "hrs_", func),
        .cols = !dplyr::any_of(c("time", "datetime", "geometry"))
      )

      anns_window[[fi]] <- ann
      rm(sl_windowed)
      gc()
    }

    extra_cols <- c("time", "datetime", "geometry")
    annotations_all[[wi]] <- do.call(
      cbind,
      c(
        list(anns_window[[1]]),
        lapply(anns_window[-1], function(x) sf::st_drop_geometry(
          dplyr::select(x, !dplyr::any_of(extra_cols))
        ))
      )
    )
  }

  extra_cols <- c("time", "datetime", "geometry")
  result <- do.call(
    cbind,
    c(
      list(annotations_all[[1]]),
      lapply(annotations_all[-1], function(x) sf::st_drop_geometry(
        dplyr::select(x, !dplyr::any_of(extra_cols))
      ))
    )
  )
  result <- sf::st_as_sf(result)

  id_cols <- dplyr::select(sf::st_drop_geometry(tracks_sf), tidx, bird)
  result <- dplyr::bind_cols(id_cols, result)
  result <- sf::st_as_sf(result)
  result <- dplyr::rename_with(result,
    .fn = ~ paste0("stp_", .x),
    .cols = !dplyr::any_of(c("tidx", "bird", "geometry"))
  )

  result
}

#' Annotate tracks with land-sea mask
#'
#' Extracts the ERA5 land-sea mask (`lsm`) for each track location in the
#' given month and attaches it as column `inst_lsm`.
#'
#' @param tracks A `data.table` or `sf` object with at least columns `x`, `y`,
#'   `datetime`, `tidx`, and `bird`.
#' @param year Integer year.
#' @param month Integer calendar month.
#' @param lsm_file Path to the land-sea mask NetCDF file. Defaults to
#'   `murmuR_path("ecmwf-era5-singlelevels/ecmwf-land_sea-mask.nc")`.
#'
#' @return An `sf` object (subset to the given month) with additional column
#'   `inst_lsm`.
#'
#' @export
annotate_lsm <- function(
  tracks,
  year,
  month,
  lsm_file = murmuR_path("ecmwf-era5-singlelevels/ecmwf-land_sea-mask.nc")
) {
  assertthat::assert_that(is.numeric(year), is.numeric(month))

  if (!file.exists(lsm_file)) {
    stop(glue::glue("LSM file not found: {lsm_file}"))
  }

  tracks_sf <- tracks_as_sf(tracks)
  tracks_sf <- tracks_sf[
    tracks_sf$datetime >= as.POSIXct(
      glue::glue("{year}-{sprintf('%02d', month)}-01 00:00:00"), tz = "UTC"
    ) &
    tracks_sf$datetime < as.POSIXct(
      glue::glue("{year}-{sprintf('%02d', month + 1)}-01 00:00:00"), tz = "UTC"
    ),
  ]

  ecmwf_lsm <- stars::read_ncdf(lsm_file, var = "lsm")
  sf::st_crs(ecmwf_lsm) <- 4326
  gc()

  ann <- split(tracks_sf, lubridate::week(tracks_sf$datetime))
  ann <- lapply(ann, function(x) {
    as.data.frame(stars::st_extract(ecmwf_lsm, at = x))
  })
  ann <- dplyr::bind_rows(ann)
  ann <- sf::st_as_sf(ann)

  id_cols <- dplyr::select(sf::st_drop_geometry(tracks_sf), tidx, bird)
  result <- dplyr::bind_cols(id_cols, ann)
  result <- sf::st_as_sf(result)
  result <- dplyr::rename_with(result,
    .fn = ~ paste0("inst_", .x),
    .cols = !dplyr::any_of(c("tidx", "bird", "geometry"))
  )

  drop_cols <- c("inst_datetime", "inst_valid_time", "inst_time")
  existing_drop <- drop_cols[drop_cols %in% names(result)]
  if (length(existing_drop) > 0) result <- dplyr::select(result, !dplyr::all_of(existing_drop))

  sf::st_drop_geometry(result)
}

#' Annotate radar-level time series with phenological variables
#'
#' Creates a per-hour data frame for the given `radar`, `year`, and `month`
#' with:
#' - `tidx`: sequential time-step index aligned with season start
#' - `datetime`: POSIXct timestamp (UTC)
#' - `yday`: day-of-year
#' - `solar_elev`: solar elevation angle (radians)
#' - `solar_azim`: solar azimuth angle (radians)
#' - `solar_elevation_change`: rate of change of solar elevation (radians/min)
#'
#' @param radar Character string radar code, e.g. `"nlhrw"`. Must be a key in
#'   [radars_named].
#' @param year Integer year.
#' @param month Integer calendar month.
#'
#' @return A `data.table` with the phenological variables described above.
#'
#' @export
annotate_phenology <- function(radar, year, month) {
  assertthat::assert_that(
    is.character(radar), radar %in% names(radars_named),
    is.numeric(year), is.numeric(month)
  )

  season <- names(Filter(function(m) month %in% m, months_seasons))
  if (length(season) == 0L) stop(glue::glue("Month {month} is not part of any configured season"))

  startmonth <- min(months_seasons[[season]])
  endmonth   <- max(months_seasons[[season]])

  datetimes <- seq.POSIXt(
    from = as.POSIXct(glue::glue("{year}-{startmonth}-01 00:00:00"), tz = "UTC"),
    to   = as.POSIXct(glue::glue("{year}-{endmonth + 1}-01 00:00:00"), tz = "UTC") -
             lubridate::hours(1),
    by   = "1 hour"
  )

  lon <- radars_named[[radar]][["lon"]]
  lat <- radars_named[[radar]][["lat"]]

  phenol <- data.table::data.table(
    tidx     = seq_along(datetimes),
    datetime = datetimes
  )
  phenol[, yday  := lubridate::yday(datetime)]
  phenol[, month := lubridate::month(datetime)]
  target_month <- month  # avoid column/parameter name clash in data.table i-expression
  phenol <- phenol[month == target_month][, month := NULL]

  sunpos <- suncalc::getSunlightPosition(phenol$datetime, lon = lon, lat = lat)
  sunpos_plus  <- suncalc::getSunlightPosition(phenol$datetime + 30, lon = lon, lat = lat)
  sunpos_minus <- suncalc::getSunlightPosition(phenol$datetime - 30, lon = lon, lat = lat)

  phenol[, solar_elev              := sunpos$altitude]
  phenol[, solar_azim              := sunpos$azimuth]
  phenol[, solar_elevation_change  := sunpos_plus$altitude - sunpos_minus$altitude]

  phenol
}

#' Annotate radar catchment area with ERA5 vertical profiles
#'
#' Extracts ERA5 pressure-level and single-level data over the radar catchment
#' circle and interpolates wind, temperature, humidity and cloud-cover profiles
#' to 50 m altitude bins (0–4950 m). Computes linear trend and 2nd-order
#' polynomial fits per variable, wind assistance metrics, and merges with
#' single-level surface variables.
#'
#' @param radar Character string radar code, e.g. `"nlhrw"`.
#' @param year Integer year.
#' @param month Integer calendar month.
#'
#' @return A `data.table` with columns `datetime`, `height` (altitude bins),
#'   and numerous `rdr_*` columns for each derived variable.
#'
#' @export
annotate_radar_vpts <- function(radar, year, month) {
  assertthat::assert_that(
    is.character(radar), radar %in% names(radars_named),
    is.numeric(year), is.numeric(month)
  )

  radar_sf <- sf::st_point(x = c(radars_named[[radar]][["lon"]],
                                  radars_named[[radar]][["lat"]])) |>
    sf::st_sfc(crs = 4326) |>
    sf::st_transform(3857) |>
    sf::st_buffer(dist = radar_dist) |>
    sf::st_transform(4326)

  mo <- sprintf("%02d", month)
  pl_file     <- murmuR_path(glue::glue("ecmwf-era5-pressurelevels/{year}/{year}{mo}.nc"))
  pl_hum_file <- murmuR_path(glue::glue("ecmwf-era5-pressurelevels/{year}/{year}{mo}_hum.nc"))
  sl_file     <- murmuR_path(glue::glue("ecmwf-era5-singlelevels/{year}/{year}{mo}.nc"))

  bbox <- sf::st_bbox(radar_sf)

  ecmwf_pl     <- read_nc_subset(pl_file,     bbox, pressure_level = NULL)
  ecmwf_pl_hum <- read_nc_subset(pl_hum_file, bbox, pressure_level = NULL)
  ecmwf_sl     <- stars::read_ncdf(sl_file)

  # Drop uppermost pressure levels
  ecmwf_pl <- dplyr::filter(ecmwf_pl, !level %in% c(400, 450))

  vals_pl     <- stars::st_extract(ecmwf_pl,     at = radar_sf, FUN = mean, na.rm = TRUE)
  vals_pl_hum <- stars::st_extract(ecmwf_pl_hum, at = radar_sf, FUN = mean, na.rm = TRUE)
  vals_sl     <- stars::st_extract(ecmwf_sl,     at = radar_sf, FUN = mean, na.rm = TRUE)

  time_dim  <- if ("time" %in% names(stars::st_dimensions(vals_pl))) "time" else "valid_time"
  datetimes <- stars::st_get_dimension_values(vals_pl, time_dim)

  # Remove large spatial rasters before future_lapply — they would otherwise be
  # captured by the closure and exceed future.globals.maxSize.
  rm(ecmwf_pl, ecmwf_pl_hum, ecmwf_sl)
  gc()

  altitude_bins <- seq(0, 4950, by = 50)

  progressr::with_progress({
    p <- progressr::progressor(along = datetimes)

    profiles <- future.apply::future_lapply(
      seq_along(datetimes),
      function(i) {
        gh_vals <- as.vector(vals_pl[, , , i]$z / 9.80665)

        heights_wind <- c(0, 100, gh_vals)
        heights_temp <- c(0, gh_vals)

        u_vals  <- c(as.numeric(vals_sl[c("u10", "u100"), , i]),
                     as.vector(vals_pl["u", , , i]$u))
        v_vals  <- c(as.numeric(vals_sl[c("v10", "v100"), , i]),
                     as.vector(vals_pl["v", , , i]$v))
        t_vals  <- c(as.numeric(vals_sl["t2m", , i]),
                     as.vector(vals_pl["t", , , i]$t))
        cc_vals <- as.vector(vals_pl["cc", , , i]$cc)
        q_vals  <- as.vector(vals_pl_hum["q", , , i]$q)
        r_vals  <- as.vector(vals_pl_hum["r", , , i]$r)

        u  <- stats::approx(heights_wind, u_vals,  altitude_bins, rule = 2)$y
        v  <- stats::approx(heights_wind, v_vals,  altitude_bins, rule = 2)$y
        t  <- stats::approx(heights_temp, t_vals,  altitude_bins, rule = 2)$y
        cc <- stats::approx(gh_vals, cc_vals, altitude_bins, rule = 2)$y
        q  <- stats::approx(gh_vals, q_vals,  altitude_bins, rule = 2)$y
        r  <- stats::approx(gh_vals, r_vals,  altitude_bins, rule = 2)$y

        fit_lm  <- function(y) stats::lm(y ~ altitude_bins)$coefficients
        fit_poly <- function(y) stats::lm(y ~ stats::poly(altitude_bins, 2))$coefficients

        make_rows <- function(name, vals) {
          tr <- fit_lm(vals)[2]
          po <- fit_poly(vals)
          list(
            trend = tr,
            poly1 = po[1], poly2 = po[2], poly3 = po[3]
          ) |> stats::setNames(paste0("rdr_", name, c("_trend", "_poly1", "_poly2", "_poly3")))
        }

        row <- data.frame(
          datetime = rep(datetimes[[i]], length(altitude_bins)),
          height   = altitude_bins,
          rdr_u = u, rdr_v = v, rdr_t = t, rdr_cc = cc, rdr_q = q, rdr_r = r,
          stringsAsFactors = FALSE
        )
        for (var in c("u", "v", "t", "cc", "q", "r")) {
          fits <- make_rows(var, get(var))
          for (nm in names(fits)) row[[nm]] <- fits[[nm]]
        }

        row$rdr_cbh  <- as.numeric(vals_sl["cbh",  , i])
        row$rdr_blh  <- as.numeric(vals_sl["blh",  , i])
        row$rdr_msl  <- as.numeric(vals_sl["msl",  , i])
        row$rdr_crr  <- as.numeric(vals_sl["crr",  , i])
        row$rdr_lsrr <- as.numeric(vals_sl["lsrr", , i])
        row$rdr_lcc  <- as.numeric(vals_sl["lcc",  , i])
        row$rdr_mcc  <- as.numeric(vals_sl["mcc",  , i])
        row$rdr_hcc  <- as.numeric(vals_sl["hcc",  , i])

        p()
        row
      },
      future.seed = TRUE
    )
  })

  profiles <- data.table::rbindlist(profiles)
  profiles <- annotate_wind_assistance(profiles, month)
  profiles
}

#' Add wind assistance metrics to radar profile data
#'
#' Computes wind speed, direction, and assistance relative to the preferred
#' migration direction for the given month, plus the altitude of maximum wind
#' assistance and the vertical distance to that optimum for each time step.
#'
#' @param profiles A `data.table` with columns `datetime`, `height`, `rdr_u`,
#'   and `rdr_v`.
#' @param month Integer calendar month.
#'
#' @return The `profiles` `data.table` with additional `rdr_wind_*` and
#'   `rdr_opt_alt` / `rdr_wa_distance_to_opt` columns.
#'
#' @keywords internal
annotate_wind_assistance <- function(profiles, month) {
  season <- names(Filter(function(m) month %in% m, months_seasons))

  preferred_dir <- if (season == "spring") 55 else 235

  profiles[, rdr_wind_speed  := sqrt(rdr_u^2 + rdr_v^2)]
  profiles[, rdr_wind_dir    := (atan2(rdr_u, rdr_v) * 180 / pi) %% 360]
  profiles[, rdr_wind_to     := (rdr_wind_dir + 180) %% 360]
  profiles[, rdr_theta       := (rdr_wind_to - preferred_dir) * pi / 180]
  profiles[, rdr_wind_assist := rdr_wind_speed * cos(rdr_theta)]

  opt_alt_dt <- profiles[, .SD[which.max(rdr_wind_assist)], by = datetime]
  opt_alt_dt <- opt_alt_dt[, .(datetime, rdr_opt_alt = height)]

  profiles <- merge(profiles, opt_alt_dt, by = "datetime", all.x = TRUE)
  profiles[, rdr_wa_distance_to_opt := rdr_opt_alt - height]
  profiles[, c("rdr_theta", "rdr_wind_dir") := NULL]

  profiles
}

#' Calculate geopotential height from ECMWF pressure-level data
#'
#' @keywords internal
add_geopot_height <- function(s) {
  s$gh <- s$z / units::set_units(9.80665, "m / s^2")
  s
}

#' Fit vertical profiles through pressure-level ECMWF data
#'
#' @keywords internal
fit_profiles <- function(d, suffix) {
  # Require at least 3 pressure levels
  if (nrow(d) < 3) {
    vars <- setdiff(names(d), "gh")
    outnames <- unlist(lapply(vars, function(v) {
      paste0(v, c("_trend", "_poly1", "_poly2", "_poly3"), suffix)
    }))
    out <- rep(NA_real_, length(outnames))
    names(out) <- outnames
    return(as.list(out))
  }

  gh <- d$gh

  reg <- function(y) {
    trend <- stats::coef(stats::.lm.fit(cbind(1, gh), y))[2] # linear slope
    poly <- stats::coef(stats::.lm.fit(cbind(1, gh, gh^2), y)) # intercept, slope1, slope2
    c(trend, poly) # 4 values
  }

  vars <- setdiff(names(d), "gh")

  fits <- lapply(vars, function(v) reg(d[[v]]))
  out <- unlist(fits, use.names = FALSE)

  outnames <- unlist(lapply(vars, function(v) {
    paste0(v, c("_trend", "_poly1", "_poly2", "_poly3"), suffix)
  }))

  stats::setNames(as.list(out), outnames)
}


#' Process a single time step of ECMWF data
#'
#' @keywords internal
process_time_profile_fit <- function(
  cube,
  vars = NULL,
  gh_col = "gh",
  ranges = c(3000, 1000)
) {
  # --- Standardize input to a plain data.table ---
  if (inherits(cube, "stars")) {
    dt <- as.data.table(cube)
    dt <- units::drop_units(dt)
  } else if (inherits(cube, "data.table")) {
    dt <- copy(cube) # avoid by-ref modification
  } else if (inherits(cube, "data.frame")) {
    dt <- as.data.table(cube)
  } else {
    stop("cube must be a stars object, data.table, or data.frame")
  }

  # Keep only requested variables (gh must always be present)
  vars <- setdiff(names(dt), gh_col)
  dt <- dt[, c(vars, gh_col, "time", "longitude", "latitude"), with = FALSE]

  # --- Process each altitude range ---
  fits_list <- lapply(ranges, function(rnge) {
    dt_range <- dt[get(gh_col) <= rnge]

    dt_range[,
      fit_profiles(
        .SD,
        suffix = glue::glue("_{rnge / 1000}km")
      ),
      by = c("time", "longitude", "latitude")
    ]
  })

  # Merge results across ranges
  out <- Reduce(
    function(x, y) merge(x, y, by = c("time", "longitude", "latitude")),
    fits_list
  )

  return(out)
}

#' Calculate vertical profile of pressure-level atmospheric conditions
#'
#' @keywords internal
calc_ecmwf_vertical_profiles <- function(
  ecmwf,
  ranges = c(3000, 1000)
) {
  dt_all <- as.data.table(ecmwf)
  dt_all[, "level" := NULL] # Should remove level since we use geopot height
  dt_all <- units::drop_units(dt_all)

  time_groups <- split(dt_all, by = "time", keep.by = TRUE)

  progressr::with_progress({
    p <- progressr::progressor(along = time_groups)

    results <- future.apply::future_lapply(
      time_groups,
      function(dt_slice) {
        out <- process_time_profile_fit(
          dt_slice,
          vars = NULL,
          gh_col = "gh",
          ranges = ranges
        )
        p()
        out
      },
      future.seed = TRUE
    )
  })

  results <- rbindlist(results)

  # Convert to stars
  dims <- c("longitude", "latitude", "time")
  results <- stars::st_as_stars(results, dims = dims, curvilinear = dims[1:2])
  sf::st_crs(results) <- 4326

  return(results)
}
