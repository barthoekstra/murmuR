#' Start IBM simulations on a Slurm cluster
#'
#' Submits one Slurm job per year x season combination where simulation output
#' files are missing. The job script must already be in place on the cluster.
#'
#' @param years Integer vector of years.
#' @param seasons Character vector of seasons. Defaults to
#'   `c("autumn", "spring")`.
#' @param cluster_user Character string. SSH login, e.g.
#'   `"user@snellius.surf.nl"`.
#' @param job_script Character string. Path to the Slurm job script on the
#'   cluster. Defaults to `"ibm-ml/simjob.sh"`.
#'
#' @return A list of `system()` return values, one per submitted job.
#'
#' @export
start_ibm_simulations_cluster <- function(
  years,
  seasons      = c("autumn", "spring"),
  cluster_user,
  job_script   = "ibm-ml/simjob.sh"
) {
  assertthat::assert_that(
    is.numeric(years),
    is.character(seasons),
    is.character(cluster_user), length(cluster_user) == 1L
  )

  results <- list()

  for (year in years) {
    for (season in seasons) {
      headings <- unlist(lapply(bird_routes[[season]], function(cohort) {
        cohort[["endogenous_heading"]]
      }))

      local_files  <- list.files(murmuR_path(glue::glue("tracks/{year}/")))
      files_present <- vapply(headings, function(h) {
        any(grepl(h, local_files)) && any(grepl(season, local_files))
      }, logical(1))

      if (!all(files_present)) {
        cmd <- glue::glue("ssh {cluster_user} sbatch {job_script} {year} {season}")
        message(glue::glue("Submitting: {cmd}"))
        results[[glue::glue("{year}_{season}")]] <- system(cmd, intern = TRUE)
      } else {
        message(glue::glue("Files already exist for {season} {year} -- skipping"))
        results[[glue::glue("{year}_{season}")]] <- NULL
      }
    }
  }

  results
}

#' Poll a Slurm cluster until all user jobs have finished
#'
#' Uses `squeue` over SSH to count remaining jobs for the authenticated user.
#' Blocks until the job count drops to zero.
#'
#' @param cluster_user Character string. SSH login.
#' @param cluster_username Character string. Username to pass to `squeue -u`.
#'   Defaults to the part of `cluster_user` before `@`.
#' @param polling_rate Numeric. Seconds between polls. Defaults to `600`
#'   (10 minutes).
#'
#' @return `TRUE` invisibly when no jobs remain.
#'
#' @export
monitor_ibm_simulations_cluster <- function(
  cluster_user,
  cluster_username = sub("@.*", "", cluster_user),
  polling_rate     = 600
) {
  assertthat::assert_that(is.character(cluster_user), length(cluster_user) == 1L)

  repeat {
    raw       <- system(
      glue::glue("ssh -q {cluster_user} squeue -u {cluster_username}"),
      intern = TRUE
    )
    jobs_left <- max(0L, length(raw) - 1L)  # subtract header line
    message(glue::glue("{Sys.time()} -- jobs remaining: {jobs_left}"))
    if (jobs_left == 0L) break
    Sys.sleep(polling_rate)
  }
  invisible(TRUE)
}

#' Transfer IBM simulation tracks from cluster to local data directory
#'
#' Uses `rsync` over SSH to copy the `tracks/` subdirectory from the cluster
#' into the local murmuR data directory.
#'
#' @param cluster_user Character string. SSH login.
#' @param cluster_tracks_path Character string. Path to `tracks/` on the
#'   cluster, e.g. `"ibm-ml/data/tracks"`.
#'
#' @return The `system()` exit code (0 on success) invisibly.
#'
#' @export
transfer_ibm_tracks_from_cluster <- function(cluster_user, cluster_tracks_path) {
  assertthat::assert_that(
    is.character(cluster_user), length(cluster_user) == 1L,
    is.character(cluster_tracks_path), length(cluster_tracks_path) == 1L
  )
  dest <- murmuR_path("tracks/")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  cmd  <- glue::glue("rsync -av {cluster_user}:{cluster_tracks_path}/. {dest}")
  invisible(system(cmd))
}

#' Transfer preprocessed ECMWF files from cluster to local data directory
#'
#' @inheritParams transfer_ibm_tracks_from_cluster
#' @param cluster_ecmwf_path Character string. Path to the preprocessed ECMWF
#'   directory on the cluster.
#'
#' @return The `system()` exit code (0 on success) invisibly.
#'
#' @export
transfer_preprocessed_ecmwf_from_cluster <- function(cluster_user,
                                                      cluster_ecmwf_path) {
  assertthat::assert_that(
    is.character(cluster_user), length(cluster_user) == 1L,
    is.character(cluster_ecmwf_path), length(cluster_ecmwf_path) == 1L
  )
  dest <- murmuR_path("processed/ecmwf-era5-singlelevels/")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  cmd  <- glue::glue("rsync -av {cluster_user}:{cluster_ecmwf_path}/. {dest}")
  invisible(system(cmd))
}
