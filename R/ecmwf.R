#' Generate ECMWF ERA5 data requests for ecmwfr
#'
#' Builds a list of ecmwfr-compatible request objects for ERA5 pressure-level
#' (main variables + humidity), and single-level data for all combinations of
#' `years` and `months`.
#'
#' @param years Integer vector of years.
#' @param months Integer vector (or list) of calendar months.
#' @param area An `sf::st_bbox()` object in WGS84 (EPSG:4326) defining the
#'   spatial domain. Defaults to [simulation_area].
#'
#' @return A named list of ecmwfr request objects.
#'
#' @export
generate_ecmwf_requests <- function(years, months, area = simulation_area) {
  grid <- expand.grid(year = years, month = unlist(months))
  pl_requests      <- suppressWarnings(
    mapply(generate_pl_request,          grid$year, grid$month,
           MoreArgs = list(area = area), SIMPLIFY = FALSE)
  )
  pl_hum_requests  <- suppressWarnings(
    mapply(generate_pl_request_humidity, grid$year, grid$month,
           MoreArgs = list(area = area), SIMPLIFY = FALSE)
  )
  sl_requests      <- suppressWarnings(
    mapply(generate_sl_request,          grid$year, grid$month,
           MoreArgs = list(area = area), SIMPLIFY = FALSE)
  )
  c(pl_requests, pl_hum_requests, sl_requests)
}

#' Execute ECMWF data requests via ecmwfr
#'
#' Downloads any missing ERA5 files by calling [ecmwfr::wf_request_batch()].
#' Requests for files that already exist on disk are skipped.
#'
#' @param requests List of ecmwfr-compatible request objects as returned by
#'   [generate_ecmwf_requests()].
#' @param workers Integer. Number of parallel download workers.
#'   Defaults to `20`.
#' @param timeout Numeric. Per-request timeout in seconds.
#'   Defaults to `50 * 3600` (50 hours).
#'
#' @return A list of local file paths for all requested files.
#'
#' @export
execute_ecmwf_request <- function(requests, workers = 20L, timeout = 50 * 3600) {
  missing   <- purrr::discard(
    lapply(requests, function(x) if (!file.exists(x$target)) x),
    is.null
  )
  if (length(missing) > 0L) {
    ecmwfr::wf_request_batch(missing, workers = workers, path = here::here(),
                             time_out = timeout)
  }
  lapply(requests, function(x) if (file.exists(x$target)) x$target)
}

#' Create a pressure-level ERA5 ecmwfr request (u, v, t, z, cc)
#'
#' @param year Integer year.
#' @param month Integer calendar month.
#' @param area An `sf::st_bbox()` object (WGS84). Defaults to [simulation_area].
#'
#' @return A named list compatible with [ecmwfr::wf_request()].
#'
#' @export
generate_pl_request <- function(year, month, area = simulation_area) {
  list(
    product_type    = "reanalysis",
    data_format     = "netcdf",
    download_format = "unarchived",
    variable        = c("u_component_of_wind", "v_component_of_wind",
                        "temperature", "geopotential", "fraction_of_cloud_cover"),
    pressure_level  = c("1000", "975", "950", "925", "900", "875",
                        "850", "825", "800", "775", "750", "700",
                        "650", "600", "550", "500"),
    year            = sprintf("%04i", year),
    month           = sprintf("%02i", month),
    day             = as.character(1:31),
    time            = paste0(sprintf("%02d", 0:23), ":00"),
    area            = c(area[["ymax"]], area[["xmin"]], area[["ymin"]], area[["xmax"]]),
    dataset_short_name = "reanalysis-era5-pressure-levels",
    target = murmuR_path(glue::glue(
      "ecmwf-era5-pressurelevels/{year}/{year}{sprintf('%02i', month)}.nc"
    ))
  )
}

#' Create a humidity pressure-level ERA5 ecmwfr request (r, q)
#'
#' @inheritParams generate_pl_request
#'
#' @return A named list compatible with [ecmwfr::wf_request()].
#'
#' @keywords internal
generate_pl_request_humidity <- function(year, month, area = simulation_area) {
  list(
    product_type    = "reanalysis",
    data_format     = "grib",
    download_format = "unarchived",
    variable        = c("relative_humidity", "specific_humidity"),
    pressure_level  = c("1000", "975", "950", "925", "900", "875",
                        "850", "825", "800", "775", "750", "700",
                        "650", "600", "550", "500"),
    year            = sprintf("%04i", year),
    month           = sprintf("%02i", month),
    day             = as.character(1:31),
    time            = paste0(sprintf("%02d", 0:23), ":00"),
    area            = c(area[["ymax"]], area[["xmin"]], area[["ymin"]], area[["xmax"]]),
    dataset_short_name = "reanalysis-era5-pressure-levels",
    target = murmuR_path(glue::glue(
      "ecmwf-era5-pressurelevels/{year}/{year}{sprintf('%02i', month)}_hum.grib"
    ))
  )
}

#' Create a single-level ERA5 ecmwfr request
#'
#' @inheritParams generate_pl_request
#'
#' @return A named list compatible with [ecmwfr::wf_request()].
#'
#' @export
generate_sl_request <- function(year, month, area = simulation_area) {
  list(
    product_type    = "reanalysis",
    data_format     = "netcdf",
    download_format = "unarchived",
    variable        = c(
      "cloud_base_height", "boundary_layer_height", "mean_sea_level_pressure",
      "10m_u_component_of_wind", "10m_v_component_of_wind",
      "100m_u_component_of_wind", "100m_v_component_of_wind",
      "convective_rain_rate", "large_scale_rain_rate",
      "2m_temperature", "low_cloud_cover", "medium_cloud_cover", "high_cloud_cover"
    ),
    year            = sprintf("%04i", year),
    month           = sprintf("%02i", month),
    day             = as.character(1:31),
    time            = paste0(sprintf("%02d", 0:23), ":00"),
    area            = c(area[["ymax"]], area[["xmin"]], area[["ymin"]], area[["xmax"]]),
    dataset_short_name = "reanalysis-era5-single-levels",
    target = murmuR_path(glue::glue(
      "ecmwf-era5-singlelevels/{year}/{year}{sprintf('%02i', month)}.nc"
    ))
  )
}

# ---------------------------------------------------------------------------
# Window aggregation functions (applied via stars::st_apply)
# ---------------------------------------------------------------------------

#' Rolling-window sum
#'
#' Computes the trailing sum over a window of `windowsize` timesteps using
#' `terra:::roll()`.
#'
#' @param x Numeric vector (a single pixel's time series).
#' @param windowsize Integer. Number of time steps in the rolling window.
#'
#' @return Numeric vector the same length as `x`.
#'
#' @export
sum_window <- function(x, windowsize = 24L) {
  terra:::roll(x, n = windowsize, fun = function(x) sum(x, na.rm = TRUE), type = "to")
}

#' Rolling-window linear slope
#'
#' Fits a simple linear regression within each trailing window and returns
#' the slope coefficient. Returns `NA` when any value in the window is `NA`.
#'
#' @inheritParams sum_window
#'
#' @return Numeric vector the same length as `x`.
#'
#' @export
slope_window <- function(x, windowsize = 24L) {
  terra:::roll(x, n = windowsize, fun = function(x) {
    if (any(is.na(x))) return(NA_real_)
    y   <- seq_along(x)
    dat <- cbind(1, y)
    stats::coef(stats::.lm.fit(dat, x))[2]
  }, type = "to")
}

#' Rolling-window minimum
#'
#' @inheritParams sum_window
#'
#' @return Numeric vector the same length as `x`.
#'
#' @export
min_window <- function(x, windowsize = 24L) {
  terra:::roll(x, n = windowsize, fun = function(x) min(x, na.rm = TRUE), type = "to")
}

#' Rolling-window maximum
#'
#' @inheritParams sum_window
#'
#' @return Numeric vector the same length as `x`.
#'
#' @export
max_window <- function(x, windowsize = 24L) {
  terra:::roll(x, n = windowsize, fun = function(x) max(x, na.rm = TRUE), type = "to")
}

#' Rolling-window standard deviation
#'
#' @inheritParams sum_window
#'
#' @return Numeric vector the same length as `x`.
#'
#' @export
std_window <- function(x, windowsize = 24L) {
  terra:::roll(x, n = windowsize, fun = function(x) stats::sd(x, na.rm = TRUE), type = "to")
}
