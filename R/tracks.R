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
