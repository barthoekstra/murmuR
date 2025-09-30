#' Annotate tracks with instantaneous ECMWF variables
#'
#' Extracts values from ERA5 pressure-level NetCDF files for each
#' spatio-temporal track location. The values are interpolated in time
#' to match the track's timestamps.
#'
#' @param tracks A data frame or `sf` object with at least columns
#'   `x` (longitude), `y` (latitude), and `datetime`.
#' @param era5_files Character vector of file paths to ERA5 NetCDF files
#'   (pressure-level).
#' @param pressure_level Numeric; pressure level in hPa to subset to. Defaults
#'   to `850`.
#'
#' @return An `sf` object containing the original `tracks` columns plus
#'   additional columns with instantaneous ECMWF variables. Extracted
#'   variable names are prefixed with `"inst_"`.
#'
#' @details
#' The function converts the input tracks to an `sf` object, computes
#' a bounding box around them, subsets the ERA5 files accordingly, and
#' interpolates values in time at each track location.
#'
#' @export
annotate_ecmwf_sl <- function(tracks, era5_files, pressure_level = 850) {
  if (is.null(pressure_level)) {
    stop("Select pressure level to annotate. Multi-level extract not possible.")
  }

  tracks <- tracks_as_sf(tracks)
  bbox <- bbox_from_tracks(tracks)

  ecmwf_stars <- lapply(era5_files, read_nc_subset, bbox, pressure_level)
  ecmwf_stars <- do.call("c", ecmwf_stars)
  sf::st_crs(ecmwf_stars) <- 4326
  ecmwf_stars <- sf::st_crop(ecmwf_stars, bbox)

  annotations <- stars::st_extract(
    ecmwf_stars,
    tracks,
    time_column = "datetime",
    interpolate_time = TRUE
  )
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
  pressure_levels
) {
  if (has_level && !is.null(pressure_level)) {
    level_index <- which(pressure_levels == pressure_level)
    cbind(
      start = c(lon_start, lat_start, level_index, 1),
      count = c(lon_count, lat_count, 1, NA)
    )
  } else if (has_level && is.null(pressure_level)) {
    cbind(
      start = c(lon_start, lat_start, 1, 1),
      count = c(lon_count, lat_count, NA, NA)
    )
  } else {
    cbind(
      start = c(lon_start, lat_start, 1),
      count = c(lon_count, lat_count, NA)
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
#' @examples
#' \dontrun{
#' file <- "era5_pressure_levels_20210101.nc"
#' bbox <- c(-10, 35, 10, 55) # Western Europe
#'
#' # Read 850 hPa level
#' subset <- read_nc_subset(file, bbox, pressure_level = 850)
#'
#' # Read all levels
#' subset_all <- read_nc_subset(file, bbox, pressure_level = NULL)
#' }
#'
#' @keywords internal
read_nc_subset <- function(era5_file, bbox, pressure_level = 850) {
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
    pressure_levels
  )

  ncdf4::nc_close(nc_info)

  # read stars object
  ncs <- stars::read_ncdf(era5_file, ncsub = ncsub, proxy = FALSE)
  ncs <- stars::st_set_dimensions(ncs, which = timename, names = "time")

  if (has_level) {
    ncs <- stars::st_set_dimensions(ncs, which = levelname, names = "level")
  }

  return(ncs)
}


# annotate_ecmwf_sl_old <- function(tracks, year, month, file.out) {
#   tracks %>%
#     st_as_sf(coords = c("x", "y"), remove = FALSE) %>%
#     st_set_crs(4326) %>%
#     filter(
#       datetime >=
#         ymd_hms(paste0(year, "-", sprintf("%02d", month), "-01 00:00:00")) &
#         datetime <
#           ymd_hms(paste0(year, "-", sprintf("%02d", month + 1), "-01 00:00:00"))
#     ) %>%
#     identity() -> tracks
#
#   ecmwf_sl_file <- paste0(
#     "data/ecmwf-era5-singlelevels/",
#     year,
#     "/",
#     year,
#     sprintf("%02d", month),
#     ".nc"
#   )
#
#   # Determine crop bounds
#   bbox <- st_bbox(tracks)
#   buffer_deg <- 0.25
#   bbox_extended <- c(
#     bbox[1] - buffer_deg,
#     bbox[2] - buffer_deg,
#     bbox[3] + buffer_deg,
#     bbox[4] + buffer_deg
#   )
#   bbox <- st_bbox(bbox_extended, crs = st_crs(4326))
#
#   system(paste(
#     "echo '",
#     paste0(
#       "Single level: ",
#       paste0(
#         "data/ecmwf-era5-singlelevels/",
#         year,
#         sprintf("%02d", month),
#         ".nc"
#       )
#     ),
#     "'"
#   ))
#   gc()
#
#   ecmwf_sl <- read_nc_subset(ecmwf_sl_file, bbox)
#
#   # Dimension correction check and handling
#   if (all(c("longitude", "latitude") %in% names(st_dimensions(ecmwf_sl)))) {
#     xdim <- "longitude"
#     ydim <- "latitude"
#   } else {
#     xdim <- "x"
#     ydim <- "y"
#   }
#
#   x_dims <- st_get_dimension_values(ecmwf_sl, which = xdim)
#   y_dims <- st_get_dimension_values(ecmwf_sl, which = ydim)
#   x_wrong <- seq(from = 0.5, to = 120.5, by = 1)
#   y_wrong <- seq(from = 92.5, to = 0.5, by = -1)
#   x_correct <- seq(
#     from = simulation_area["xmin"],
#     to = simulation_area["xmax"],
#     by = 0.25
#   )
#   y_correct <- seq(
#     from = simulation_area["ymax"],
#     to = simulation_area["ymin"],
#     by = -0.25
#   )
#
#   if (all(x_wrong == x_dims) & all(y_wrong == y_dims)) {
#     ecmwf_sl <- st_set_dimensions(ecmwf_sl, which = xdim, values = x_correct)
#     ecmwf_sl <- st_set_dimensions(ecmwf_sl, which = ydim, values = y_correct)
#   }
#
#   st_crs(ecmwf_sl) <- 4326
#   ecmwf_sl <- st_crop(ecmwf_sl, bbox)
#   gc()
#
#   annotations_sl <- tracks %>%
#     split(week(tracks$datetime)) %>%
#     map(\(x) {
#       as.data.frame(st_extract(
#         ecmwf_sl,
#         at = x,
#         time_column = "datetime",
#         interpolate_time = FALSE
#       ))
#     })
#
#   annotations_sl <- bind_rows(annotations_sl) %>%
#     st_as_sf()
#   annotations_sl["time"] <- NULL
#
#   tracks_id_cols <- tracks %>%
#     dplyr::select(tidx, bird) %>%
#     st_drop_geometry()
#
#   annotations_sl <- bind_cols(tracks_id_cols, annotations_sl) %>%
#     st_as_sf() %>%
#     rename_with(
#       .fn = ~ paste0("inst_", .x),
#       .cols = -c("tidx", "bird", "geometry")
#     ) %>%
#     st_drop_geometry()
#
#   remove_cols <- c("inst_datetime", "inst_valid_time")
#   existing_cols_remove <- remove_cols[remove_cols %in% colnames(annotations_sl)]
#
#   if (length(existing_cols_remove) > 0) {
#     annotations_sl <- annotations_sl %>% select(-all_of(existing_cols_remove))
#   }
#
#   rm(ecmwf_sl)
#   saveRDS(annotations_sl, file.out)
#   gc()
# }
#
# read_nc_subset_old <- function(file_path, bbox, level = 850) {
#   nc_info <- ncdf4::nc_open(file_path, write = FALSE)
#
#   lon_values <- ncvar_get(nc_info, "longitude")
#   lat_values <- ncvar_get(nc_info, "latitude")
#
#   lon_indices <- which(lon_values >= bbox[1] & lon_values <= bbox[3])
#   lat_indices <- which(lat_values >= bbox[2] & lat_values <= bbox[4])
#
#   # Get the min and max indices
#   lon_start <- min(lon_indices)
#   lon_count <- length(lon_indices)
#   lat_start <- min(lat_indices)
#   lat_count <- length(lat_indices)
#
#   # Standardize time dimension name
#   timenames <- c("time", "valid_time")
#   timename <- timenames[which(timenames %in% names(nc_info$dim))]
#
#   # Check if this is a pressure-level file
#   levelnames <- c("level", "pressure_level")
#   has_level <- levelnames %in% names(nc_info$dim)
#   levelname <- NULL
#   if (any(has_level)) {
#     levelname <- levelnames[which(has_level)]
#     has_level <- TRUE
#   } else {
#     has_level <- FALSE
#   }
#
#   if (has_level && !is.null(level)) {
#     pressure_levels <- ncvar_get(nc_info, levelname)
#     level_index <- which(pressure_levels == level)
#
#     ncsub <- cbind(
#       start = c(lon_start, lat_start, level_index, 1),
#       count = c(lon_count, lat_count, 1, NA)
#     )
#   } else if (has_level && is.null(level)) {
#     ncsub <- cbind(
#       start = c(lon_start, lat_start, 1, 1),
#       count = c(lon_count, lat_count, NA, NA)
#     )
#   } else {
#     ncsub <- cbind(
#       start = c(lon_start, lat_start, 1),
#       count = c(lon_count, lat_count, NA)
#     )
#   }
#
#   nc_close(nc_info)
#
#   result <- read_ncdf(file_path, ncsub = ncsub, proxy = FALSE)
#   result <- st_set_dimensions(result, which = timename, names = "time")
#
#   if (has_level) {
#     result <- st_set_dimensions(result, which = levelname, names = "level")
#   }
#
#   return(result)
# }

tracks_as_sf <- function(tracks) {
  tracks <- sf::st_as_sf(
    tracks,
    coords = c("x", "y"),
    remove = FALSE,
    crs = 4326
  )
}

# get_lonlat_indices <- function(lon_values, lat_values, bbox) {
#   lon_indices <- which(lon_values >= bbox[1] & lon_values <= bbox[3])
#   lat_indices <- which(lat_values >= bbox[2] & lat_values <= bbox[4])
#   list(
#     lon_start = min(lon_indices),
#     lon_count = length(lon_indices),
#     lat_start = min(lat_indices),
#     lat_count = length(lat_indices)
#   )
# }
#
# build_ncsub <- function(
#   lon_start,
#   lon_count,
#   lat_start,
#   lat_count,
#   has_level,
#   pressure_level,
#   pressure_levels
# ) {
#   if (has_level && !is.null(pressure_level)) {
#     level_index <- which(pressure_levels == pressure_level)
#     cbind(
#       start = c(lon_start, lat_start, level_index, 1),
#       count = c(lon_count, lat_count, 1, NA)
#     )
#   } else if (has_level && is.null(pressure_level)) {
#     cbind(
#       start = c(lon_start, lat_start, 1, 1),
#       count = c(lon_count, lat_count, NA, NA)
#     )
#   } else {
#     cbind(
#       start = c(lon_start, lat_start, 1),
#       count = c(lon_count, lat_count, NA)
#     )
#   }
# }
