# Helper functions for testthat tests
# Integration tests that require real data are skipped when data is unavailable.

#' Skip integration test when sample data is not present
#'
#' Call inside a `test_that()` block. Tests are skipped unless
#' `options(murmuR.data_path = ...)` points at a directory containing
#' `processed/model_data/nlhrw`.
skip_if_no_data <- function() {
  testthat::skip_if(
    !dir.exists(murmuR_path("processed/model_data/nlhrw")),
    paste0(
      "Sample data not available. ",
      "Set options(murmuR.data_path = <path>) to enable integration tests."
    )
  )
}

# ---------------------------------------------------------------------------
# Synthetic data builders shared across test files
# ---------------------------------------------------------------------------

#' Build a minimal prediction data.table for measures tests
#'
#' Creates a synthetic data.table with the columns expected by
#' `add_night_ranks()` and related functions.
#'
#' @param n_nights Number of distinct nights (night_num values).
#' @param n_hours  Hourly timesteps per night.
#' @param n_heights Number of height bins per hour.
#' @param seed     Random seed for reproducibility.
make_measures_dt <- function(n_nights = 15, n_hours = 8, n_heights = 20,
                              seed = 42L) {
  set.seed(seed)

  # Build a grid: night × hour × height
  base_dt <- data.table::CJ(
    night_num = seq_len(n_nights),
    hour      = seq_len(n_hours),
    height    = seq(50, by = 50, length.out = n_heights)
  )

  # Assign a datetime (arbitrary; one entry per night × hour)
  origin <- as.POSIXct("2020-09-01 18:00:00", tz = "UTC")
  base_dt[, datetime := origin +
            (night_num - 1L) * 8 * 3600 +
            (hour - 1L)      * 3600]

  # Simulated "truth" migration density and response
  base_dt[, dens     := pmax(0, stats::rnorm(.N, mean = 10, sd = 5))]
  base_dt[, truth    := dens]
  base_dt[, response := pmax(0, dens + stats::rnorm(.N, sd = 3))]
  base_dt[, vid      := sum(dens) * 0.05, by = datetime]
  base_dt[, mtr      := sum(dens) * 0.05, by = .(night_num, hour)]

  base_dt[, hour := NULL]
  base_dt
}
