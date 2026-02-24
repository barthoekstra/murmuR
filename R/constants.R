#' Named list of radar station coordinates
#'
#' Each entry gives the `lat` and `lon` of a Dutch weather radar station.
#' Currently includes:
#' - `nlhrw`: Herwijnen (51.8371°N, 5.138°E)
#' - `nldhl`: Den Helder (52.9528°N, 4.7906°E)
#'
#' @export
radars_named <- list(
  "nlhrw" = list(lat = 51.8371, lon = 5.138),
  "nldhl" = list(lat = 52.9528, lon = 4.7906)
)

#' Simulation area bounding box (WGS84)
#'
#' Spatial domain used for ECMWF ERA5 data requests and IBM simulations:
#' 10°W – 20°E, 40°N – 63°N.
#'
#' @export
simulation_area <- sf::st_bbox(
  c(xmin = -10, xmax = 20, ymin = 40, ymax = 63),
  crs = sf::st_crs(4326)
)

#' Bird migration routes (cohort definitions)
#'
#' A nested list of cohort parameters by season. Each cohort specifies:
#' - `endogenous_heading`: degrees clockwise from north
#' - `target_pos`: list with `target_lat` and `target_lon`
#'
#' @export
bird_routes <- list(
  autumn = list(
    cohort1 = list(
      endogenous_heading = 215,
      target_pos = list(target_lat = 36, target_lon = -5)
    ),
    cohort2 = list(
      endogenous_heading = 270,
      target_pos = list(target_lat = 48, target_lon = -18)
    )
  ),
  spring = list(
    cohort1 = list(
      endogenous_heading = 35,
      target_pos = list(target_lat = 66, target_lon = 24)
    ),
    cohort2 = list(
      endogenous_heading = 90,
      target_pos = list(target_lat = 56, target_lon = 29)
    )
  )
)

#' Radar catchment radius (metres)
#'
#' Default radius of the circular radar catchment area used for track
#' intersection and radar annotation.
#'
#' @export
radar_dist <- 100000L

#' IBM pressure level (hPa)
#'
#' The pressure level at which simulated birds are assumed to fly.
#'
#' @export
ibm_pressurelevel <- 850L

#' ECMWF time-window sizes (hours)
#'
#' Rolling-window sizes used when computing pre-processed ERA5 single-level
#' aggregations. Corresponds to 3 h, 24 h, 72 h, and 168 h (7 days).
#'
#' @export
ecmwf_windows <- c(3L, 24L, 72L, 168L)

#' ECMWF window aggregation functions
#'
#' Names of the aggregation functions applied to each time window during ERA5
#' preprocessing: `sum`, `slope`, `min`, `max`, `std`.
#'
#' @export
ecmwf_functions <- c("sum", "slope", "min", "max", "std")

#' Season month ranges
#'
#' Named list mapping each season to the calendar months it covers:
#' - `autumn`: August–November (months 8–11)
#' - `spring`: February–May (months 2–5)
#'
#' @export
months_seasons <- list(
  autumn = c(8L, 9L, 10L, 11L),
  spring = c(2L, 3L, 4L, 5L)
)
