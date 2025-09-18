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
