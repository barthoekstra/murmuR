#' @keywords internal
#' @import data.table
NULL

.murmuR_default_options <- list(
  murmuR.ibm_pressurelevel = 850L, # Integer literal for pressure level in hPa
  murmuR.seasons = list(spring = 2:5, autumn = 8:11), # Months in seasons
  murmuR.bird_cohorts = list(
    autumn = list(
      cohort1 = list(
        endogenous_heading = 215,
        target_pos = list(
          target_lat = 36,
          target_lon = -5
        )
      ),
      cohort2 = list(
        endogenous_heading = 270,
        target_pos = list(
          target_lat = 48,
          target_lon = -18
        )
      )
    ),
    spring = list(
      cohort1 = list(
        endogenous_heading = 35,
        target_pos = list(
          target_lat = 66,
          target_lon = 24
        )
      ),
      cohort2 = list(
        endogenous_heading = 90,
        target_pos = list(
          target_lat = 56,
          target_lon = 29
        )
      )
    )
  )
)

.onLoad <- function(libname, pkgname) {
  op <- options()
  toset <- !(names(.murmuR_default_options) %in% names(op))
  if (any(toset)) options(.murmuR_default_options[toset])
}
