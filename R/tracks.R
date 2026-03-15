#' Convert raw simulation outputs to datatable
#'
#' @param x List of raw simulation outputs
#' @param groundspeeds If TRUE retain simulation groundspeeds
#' @param directions If TRUE retain simulation directions
#'
#' @returns data.table with columns `tidx`, `bird` (id), `x`, `y`, `state` and
#'  optionally `groundspeed` and `direction`
#' @export
raw_tracks_to_datatable <- function(
  x,
  groundspeeds = FALSE,
  directions = FALSE
) {
  timesteps <- dim(x$states)[1]
  nbirds <- dim(x$states)[2]

  # Index grid (tidx, bird)
  dt <- data.table::data.table(
    tidx = rep(seq_len(timesteps), times = nbirds),
    bird = rep(seq_len(nbirds), each = timesteps)
  )

  # Trajectories (3D: tidx, bird, coord)
  traj <- x$trajectories
  dt[, `:=`(
    x = as.vector(traj[,, 1]),
    y = as.vector(traj[,, 2])
  )]

  states_vec <- as.vector(x$states)
  dt[, "state" := states_vec]

  # Datetime might not be present
  if ("time" %in% names(x)) {
    times_vec <- rep(as.POSIXct(as.vector(x$time), tz = "UTC"), times = nbirds)
    dt[, "datetime" := times_vec]
    setcolorder(dt, c("tidx", "datetime", "bird", "x", "y", "state"))
  }

  # Groundspeeds and directions are optional
  if (groundspeeds) {
    if (!is.null(x$groundspeeds)) {
      groundspeeds_vec <- as.vector(x$groundspeeds)
      dt[, "groundspeed" := groundspeeds_vec]
    } else {
      warning("groundspeeds is TRUE, but no groundspeeds in track file")
    }
  }

  if (directions) {
    if (!is.null(x$directions)) {
      directions_vec <- as.vector(x$directions)
      dt[, "direction" := directions_vec]
    } else {
      warning("directions is TRUE, but no directions in track file")
    }
  }

  return(dt)
}

#' Bind simulation tracks into a data.table
#'
#' @param tracks_list List of raw simulation outputs
#' @param ... Arguments passed to [raw_tracks_to_datatable()], i.e.
#'   `groundspeeds = TRUE` or `directions = TRUE`.
#'
#' @returns data.table with columns `tidx`, `bird` (id), `x`, `y`, `state` and
#'  optionally `datetime`, `groundspeed` and `direction`. `bird` has been
#'  adjusted so that IDs remain unique across simulations. Adds `sim_id` to
#'  identify simulations.
#'
#' @export
bind_tracks <- function(tracks_list, ...) {
  assertthat::assert_that(is.list(tracks_list), length(tracks_list) > 0)

  nbirds_vec <- vapply(
    tracks_list,
    function(x) dim(x$states)[2],
    integer(1)
  )

  offsets <- c(0L, cumsum(utils::head(nbirds_vec, -1)))
  dt_list <- lapply(seq_along(tracks_list), function(i) {
    dt <- raw_tracks_to_datatable(tracks_list[[i]], ...)
    data.table::set(dt, j = "bird", value = dt[["bird"]] + offsets[i])
    dt[, "sim_id" := i]
    dt
  })

  data.table::rbindlist(dt_list)
}

#' Intersect simulation tracks with an sf geometry
#'
#' Filters a `data.table` of tracks to keep only the birds that appear inside
#' an sf polygon (e.g. a radar catchment area or a wedge buffer). For each
#' qualifying bird the full trajectory is retained so that context before and
#' after the polygon intersection is preserved.
#'
#' @param tracks A `data.table` with at least columns `bird`, `x` (longitude)
#'   and `y` (latitude).
#' @param geometry An `sf` object with a single polygon (or multipolygon)
#'   geometry in CRS 4326.
#' @param x_col Name of the longitude column. Defaults to `"x"`.
#' @param y_col Name of the latitude column. Defaults to `"y"`.
#'
#' @return A `data.table` containing all rows for birds that have at least one
#'   location inside `geometry`. The original column structure is preserved.
#'
#' @export
intersect_tracks <- function(tracks, geometry, x_col = "x", y_col = "y") {
  assertthat::assert_that(
    data.table::is.data.table(tracks),
    inherits(geometry, "sf") || inherits(geometry, "sfc")
  )

  bbox <- sf::st_bbox(geometry)
  # Fast pre-filter: drop birds that never enter the bounding box
  candidate_birds <- tracks[
    get(x_col) >= bbox["xmin"] & get(x_col) <= bbox["xmax"] &
    get(y_col) >= bbox["ymin"] & get(y_col) <= bbox["ymax"],
    unique(bird)
  ]

  if (length(candidate_birds) == 0L) return(tracks[0L])

  candidates <- tracks[bird %in% candidate_birds]

  pts <- sf::st_as_sf(
    candidates,
    coords = c(x_col, y_col),
    remove = FALSE,
    crs = 4326
  )

  inside <- as.vector(sf::st_intersects(pts, geometry, sparse = FALSE))
  birds_inside <- unique(candidates[inside, bird])

  tracks[bird %in% birds_inside]
}

#' Filter simulation tracks to a single contiguous radar passage
#'
#' Removes birds with multiple distinct passages through the wedge/radar area,
#' and trims each remaining bird's trajectory so it starts at the beginning of
#' the flight that first enters the target area and ends at the last target
#' time-step. Birds that are never on land at the start of their target passage
#' (i.e. always `state == 0` up to first entry) are also retained.
#'
#' Requires columns: `bird`, `tidx`, `x`, `y`, `state`, `groundspeed`,
#' `direction`, `pref_dir`, `radar`, `wedge`.
#'
#' @param t A `data.table` of tracks already tagged with `radar` and `wedge`
#'   logical columns.
#'
#' @return A filtered `data.table` with the same columns as `t`.
#'
#' @export
filter_relevant_tracks <- function(t) {
  t <- t[order(bird, tidx)]
  data.table::setkey(t, bird, tidx)

  t[, in_target := wedge == TRUE | radar == TRUE]
  t[, period_id := cumsum(c(TRUE, diff(in_target) != 0)), by = bird]

  bird_periods <- t[in_target == TRUE, .(num_periods = data.table::uniqueN(period_id)), by = bird]
  birds_single <- bird_periods[num_periods == 1L, bird]
  t <- t[bird %in% birds_single]

  first_tidx <- t[(wedge == TRUE | radar == TRUE), .(first_tidx = min(tidx)), by = bird]
  last_tidx  <- t[(wedge == TRUE | radar == TRUE), .(last_tidx  = max(tidx)), by = bird]

  t[, flight_id := cumsum(c(TRUE, diff(state) != 0)), by = bird]

  flight_at_first <- t[first_tidx, on = .(bird, tidx = first_tidx),
                       .(bird, flight_in_target = flight_id)]
  flight_starts   <- t[, .(min_tidx = min(tidx)), by = .(bird, flight_id)]
  first_flight_start <- flight_starts[flight_at_first, on = .(bird, flight_id = flight_in_target)]
  first_flight_start[, tidx_departure := pmax(1L, min_tidx - 1L)]

  filtered_t <- t[first_flight_start, on = "bird"][
    last_tidx, on = "bird"
  ][
    tidx >= tidx_departure & tidx <= last_tidx
  ]

  last_state0 <- filtered_t[state == 0, .(last_state0_tidx = max(tidx)), by = bird]
  filtered_t  <- filtered_t[last_state0, on = "bird"][tidx >= last_state0_tidx][, last_state0_tidx := NULL]

  keep_cols <- c("tidx", "bird", "x", "y", "state", "groundspeed", "direction",
                 "pref_dir", "radar", "wedge")
  keep_cols <- intersect(keep_cols, names(filtered_t))
  filtered_t[, ..keep_cols]
}

#' Aggregate chunk-level track files into season-level RDS
#'
#' Reads a list of per-chunk RDS files, binds them into a single `data.table`,
#' and writes the result to `file_out`. If `file_out` already exists it is
#' silently skipped.
#'
#' @param files Character vector of chunk RDS file paths.
#' @param file_out Output file path for the aggregated RDS.
#' @param overwrite Logical; if `TRUE` overwrite an existing `file_out`.
#'   Defaults to `FALSE`.
#'
#' @return The aggregated `data.table` (invisibly).
#'
#' @export
aggregate_tracks <- function(files, file_out, overwrite = FALSE) {
  assertthat::assert_that(is.character(files), length(files) > 0L)
  assertthat::assert_that(is.character(file_out), length(file_out) == 1L)

  if (file.exists(file_out) && !overwrite) {
    message(glue::glue("Skipping -- {file_out} already exists"))
    return(invisible(NULL))
  }

  tracks <- data.table::rbindlist(lapply(files, readRDS))
  dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)
  saveRDS(tracks, file_out)
  invisible(tracks)
}
