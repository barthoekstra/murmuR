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
    ecmwf_stars <- do.call(c, c(merged_groups, along = "time"))

    # Make sure time dimension is always ascending
    tvals <- stars::st_get_dimension_values(ecmwf_stars, "time")
    ord <- order(tvals)
    ecmwf_stars <- ecmwf_stars[,,,, ord]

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
        out <- murmuR:::process_time_profile_fit(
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
