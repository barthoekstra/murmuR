#' Add per-night VID rank columns to a prediction data.table
#'
#' Groups predictions by `night_num`, sums the per-height predicted and
#' observed densities into a nightly VID, then ranks nights from highest to
#' lowest VID. Both full-column and low-altitude (≤ `height_cutoff` m) ranks
#' are computed and merged back onto `dt`.
#'
#' @param dt A `data.table` with columns: `datetime`, `height`, `dens`,
#'   `truth`, `response`, `vid`, `night_num`. Typically obtained from
#'   `task$data()` inside an mlr3 measure's `.score()` method.
#' @param height_cutoff Numeric. Maximum height (m) for the low-altitude rank.
#'   Defaults to `250`.
#'
#' @return `dt` with four additional columns:
#'   `vid_sum_pred_rank`, `vid_sum_truth_rank`,
#'   `vid_sum_pred_rank_low`, `vid_sum_truth_rank_low`.
#'
#' @export
add_night_ranks <- function(dt, height_cutoff = 250) {
  calculate_ranks <- function(data, height_filter = NULL, suffix = "") {
    data |>
      {\(x) if (!is.null(height_filter)) dplyr::filter(x, height <= height_filter) else x}() |>
      dplyr::group_by(datetime) |>
      dplyr::mutate(
        vid_pred  = sum(response) * 0.05,
        vid_truth = sum(dens)     * 0.05
      ) |>
      dplyr::ungroup() |>
      dplyr::select(-c(dens, truth, response)) |>
      dplyr::distinct() |>
      dplyr::group_by(night_num) |>
      dplyr::mutate(
        vid_sum_pred  = sum(vid_pred),
        vid_sum_truth = sum(vid_truth)
      ) |>
      dplyr::slice_head(n = 1) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        !!paste0("vid_sum_pred_rank",  suffix) := rank(-vid_sum_pred,  ties.method = "min"),
        !!paste0("vid_sum_truth_rank", suffix) := rank(-vid_sum_truth, ties.method = "min")
      ) |>
      dplyr::select(
        night_num,
        !!paste0("vid_sum_pred_rank",  suffix),
        !!paste0("vid_sum_truth_rank", suffix)
      )
  }

  dtsub <- dt[, .(datetime, height, dens, truth, response, vid, night_num)]

  ranks_all <- calculate_ranks(dtsub)
  ranks_low <- calculate_ranks(dtsub, height_filter = height_cutoff, suffix = "_low")

  dt <- dt[ranks_all, on = "night_num"]
  dt <- dt[ranks_low, on = "night_num"]

  dt
}

#' Calculate how many of the top-N migration nights were correctly identified
#'
#' @param dt A `data.table` as returned by [add_night_ranks()].
#' @param top Integer. Number of peak nights to consider. Defaults to `10`.
#' @param height_cutoff Logical. If `TRUE`, use the low-altitude rank columns.
#'   Defaults to `FALSE`.
#'
#' @return A single integer: the number of true top-`top` nights that also
#'   appear in the predicted top-`top`.
#'
#' @export
calculate_top_nights_identified <- function(dt, top = 10, height_cutoff = FALSE) {
  truth_col <- if (height_cutoff) "vid_sum_truth_rank_low" else "vid_sum_truth_rank"
  pred_col  <- if (height_cutoff) "vid_sum_pred_rank_low"  else "vid_sum_pred_rank"
  truth_sym <- rlang::sym(truth_col)
  pred_sym  <- rlang::sym(pred_col)

  dt |>
    dplyr::filter(!!truth_sym <= top) |>
    dplyr::select(night_num, !!pred_sym, !!truth_sym) |>
    dplyr::distinct() |>
    dplyr::summarise(nr_identified = sum(!!pred_sym %in% seq_len(top))) |>
    dplyr::pull(nr_identified)
}

#' Calculate how many nights are needed to capture a given migration proportion
#'
#' Sorts nights by predicted rank (best first) and accumulates migration
#' traffic (`mtr`) until the cumulative proportion of the season total reaches
#' `prop`. Returns the rank at which this threshold is crossed, optionally as
#' a ratio relative to the truth rank.
#'
#' @param dt A `data.table` as returned by [add_night_ranks()].
#' @param prop Numeric in (0, 1). Target cumulative proportion. Defaults to `0.5`.
#' @param height_cutoff Logical. Use low-altitude ranks. Defaults to `FALSE`.
#' @param relative_to_truth Logical. If `TRUE`, return
#'   `truth_rank / pred_rank`. Defaults to `FALSE`.
#'
#' @return A single numeric value.
#'
#' @export
calculate_nights_for_prop <- function(dt, prop = 0.5, height_cutoff = FALSE,
                                      relative_to_truth = FALSE) {
  truth_col <- if (height_cutoff) "vid_sum_truth_rank_low" else "vid_sum_truth_rank"
  pred_col  <- if (height_cutoff) "vid_sum_pred_rank_low"  else "vid_sum_pred_rank"
  truth_sym <- rlang::sym(truth_col)
  pred_sym  <- rlang::sym(pred_col)

  timestep      <- diff(dt$datetime)
  timestep      <- timestep[timestep > 0]
  timestep_corr <- as.numeric(timestep[which.max(table(timestep))]) / 3600

  pull_rank_at_prop <- function(data, rank_sym) {
    data |>
      dplyr::arrange(!!rank_sym) |>
      dplyr::select(datetime, mtr, night_num, !!rank_sym) |>
      dplyr::distinct() |>
      dplyr::mutate(
        mt        = cumsum(mtr * timestep_corr),
        season_mt = max(mt),
        prop_mt   = mt / season_mt
      ) |>
      dplyr::filter(prop_mt >= !!prop) |>
      utils::head(1) |>
      dplyr::pull(!!rank_sym)
  }

  pred_nights  <- pull_rank_at_prop(dt, pred_sym)
  truth_nights <- pull_rank_at_prop(dt, truth_sym)

  if (relative_to_truth) truth_nights / pred_nights else pred_nights - truth_nights
}

#' Calculate the migration proportion captured by the top-N predicted nights
#'
#' @param dt A `data.table` as returned by [add_night_ranks()].
#' @param top Integer. Number of predicted-top nights to evaluate. Defaults to `10`.
#' @param height_cutoff Logical. Use low-altitude ranks. Defaults to `FALSE`.
#' @param relative_to_truth Logical. If `TRUE`, return proportion relative to
#'   the truth top-N; otherwise relative to the season total. Defaults to `FALSE`.
#'
#' @return A single numeric value in (0, ∞).
#'
#' @export
calculate_proportion_migration <- function(dt, top = 10, height_cutoff = FALSE,
                                           relative_to_truth = FALSE) {
  truth_col <- if (height_cutoff) "vid_sum_truth_rank_low" else "vid_sum_truth_rank"
  pred_col  <- if (height_cutoff) "vid_sum_pred_rank_low"  else "vid_sum_pred_rank"
  truth_sym <- rlang::sym(truth_col)
  pred_sym  <- rlang::sym(pred_col)

  timestep      <- diff(dt$datetime)
  timestep      <- timestep[timestep > 0]
  timestep_corr <- as.numeric(timestep[which.max(table(timestep))]) / 3600

  data_mt <- dt |>
    dplyr::select(datetime, mtr) |>
    dplyr::distinct() |>
    dplyr::mutate(data_mt = cumsum(mtr * timestep_corr)) |>
    dplyr::pull(data_mt) |>
    max()

  peak_mt <- function(data, rank_sym) {
    data |>
      dplyr::filter(!!rank_sym <= top) |>
      dplyr::select(datetime, mtr) |>
      dplyr::distinct() |>
      dplyr::mutate(peak_mt = cumsum(mtr * timestep_corr)) |>
      dplyr::pull(peak_mt) |>
      max()
  }

  peaknight_mt       <- peak_mt(dt, pred_sym)
  peaknight_mt_truth <- peak_mt(dt, truth_sym)

  if (relative_to_truth) peaknight_mt / peaknight_mt_truth else peaknight_mt / data_mt
}

#' Calculate how many of the top-N peak hours were correctly identified
#'
#' @param dt A `data.table` with columns `datetime`, `height`, `dens`, `truth`,
#'   `response`, `vid`, `night_num`.
#' @param top Integer. Number of peak hours to consider. Defaults to `100`.
#' @param height_cutoff Logical. If `TRUE`, restrict to heights ≤ 250 m.
#'   Defaults to `FALSE`.
#'
#' @return A single integer.
#'
#' @export
calculate_peak_hours_identified <- function(dt, top = 100, height_cutoff = FALSE) {
  if (height_cutoff) dt <- dplyr::filter(dt, height <= 250)

  peakhours <- dt |>
    dplyr::group_by(datetime) |>
    dplyr::mutate(
      vid_pred  = sum(response) * 0.05,
      vid_truth = sum(dens)     * 0.05
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-c(dens, truth, response, vid, height)) |>
    dplyr::distinct() |>
    dplyr::mutate(
      vid_pred_rank  = rank(-vid_pred,  ties.method = "max"),
      vid_truth_rank = rank(-vid_truth, ties.method = "max")
    ) |>
    dplyr::filter(vid_truth_rank <= top) |>
    dplyr::select(vid_pred_rank, vid_truth_rank)

  sum(peakhours$vid_pred_rank %in% peakhours$vid_truth_rank)
}

# ---------------------------------------------------------------------------
# mlr3 custom measure R6 classes
# ---------------------------------------------------------------------------

#' @keywords internal
MeasureRegrPeakHoursIdentified <- R6::R6Class(
  "MeasureRegrPeakHoursIdentified",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.peakhours", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 10), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_peak_hours_identified(dt, top = 100, height_cutoff = FALSE)
    }
  )
)

#' @keywords internal
MeasureRegrPeakHoursIdentifiedLowAltitude <- R6::R6Class(
  "MeasureRegrPeakHoursIdentifiedLowAltitude",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.peakhourslowalt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 10), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_peak_hours_identified(dt, top = 100, height_cutoff = TRUE)
    }
  )
)

#' @keywords internal
MeasureRegrPeakNightsIdentified <- R6::R6Class(
  "MeasureRegrPeakNightsIdentified",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.peaknights", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 10), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_top_nights_identified(add_night_ranks(dt), top = 10, height_cutoff = FALSE)
    }
  )
)

#' @keywords internal
MeasureRegrPeakNightsIdentifiedLowAltitude <- R6::R6Class(
  "MeasureRegrPeakNightsIdentifiedLowAltitude",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.peaknightslowalt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 10), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_top_nights_identified(add_night_ranks(dt), top = 10, height_cutoff = TRUE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationProportion <- R6::R6Class(
  "MeasureRegrMigrationProportion",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.propmig", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 1), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_proportion_migration(add_night_ranks(dt), top = 10, height_cutoff = FALSE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationProportionRelToTruth <- R6::R6Class(
  "MeasureRegrMigrationProportionRelToTruth",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.propmigrtt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 1), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_proportion_migration(add_night_ranks(dt), top = 10,
                                     height_cutoff = FALSE, relative_to_truth = TRUE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationProportionLowAltitude <- R6::R6Class(
  "MeasureRegrMigrationProportionLowAltitude",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.propmiglowalt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 1), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_proportion_migration(add_night_ranks(dt), top = 10, height_cutoff = TRUE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationProportionLowAltitudeRelToTruth <- R6::R6Class(
  "MeasureRegrMigrationProportionLowAltitudeRelToTruth",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.propmiglowaltrtt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, 1), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_proportion_migration(add_night_ranks(dt), top = 10,
                                     height_cutoff = TRUE, relative_to_truth = TRUE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationNightsNeeded <- R6::R6Class(
  "MeasureRegrMigrationNightsNeeded",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.nightsneeded", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(-Inf, Inf), minimize = TRUE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5,
                                relative_to_truth = FALSE, height_cutoff = FALSE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationNightsNeededLowAlt <- R6::R6Class(
  "MeasureRegrMigrationNightsNeededLowAlt",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.nightsneededlowalt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(-Inf, Inf), minimize = TRUE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5,
                                relative_to_truth = FALSE, height_cutoff = TRUE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationNightsNeededRelToTruth <- R6::R6Class(
  "MeasureRegrMigrationNightsNeededRelToTruth",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.nightsneededrtt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, Inf), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5,
                                relative_to_truth = TRUE, height_cutoff = FALSE)
    }
  )
)

#' @keywords internal
MeasureRegrMigrationNightsNeededLowAltRelToTruth <- R6::R6Class(
  "MeasureRegrMigrationNightsNeededLowAltRelToTruth",
  inherit = mlr3::MeasureRegr,
  public  = list(
    initialize = function() {
      super$initialize(id = "regr.nightsneededlowaltrtt", packages = character(),
                       properties = "requires_task", predict_type = "response",
                       range = c(0, Inf), minimize = FALSE)
    }
  ),
  private = list(
    .score = function(prediction, task, ...) {
      dt <- task$data(rows = prediction$row_ids,
                      cols = c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt"))
      dt$truth    <- prediction$data$truth
      dt$response <- prediction$data$response
      calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5,
                                relative_to_truth = TRUE, height_cutoff = TRUE)
    }
  )
)

# Register all custom measures with the mlr3 dictionary
mlr3::mlr_measures$add("regr.peaknights",          MeasureRegrPeakNightsIdentified)
mlr3::mlr_measures$add("regr.peaknightslowalt",     MeasureRegrPeakNightsIdentifiedLowAltitude)
mlr3::mlr_measures$add("regr.propmig",              MeasureRegrMigrationProportion)
mlr3::mlr_measures$add("regr.propmiglowalt",        MeasureRegrMigrationProportionLowAltitude)
mlr3::mlr_measures$add("regr.propmigrtt",           MeasureRegrMigrationProportionRelToTruth)
mlr3::mlr_measures$add("regr.propmiglowaltrtt",     MeasureRegrMigrationProportionLowAltitudeRelToTruth)
mlr3::mlr_measures$add("regr.peakhours",            MeasureRegrPeakHoursIdentified)
mlr3::mlr_measures$add("regr.peakhourslowalt",      MeasureRegrPeakHoursIdentifiedLowAltitude)
mlr3::mlr_measures$add("regr.nightsneeded",         MeasureRegrMigrationNightsNeeded)
mlr3::mlr_measures$add("regr.nightsneededlowalt",   MeasureRegrMigrationNightsNeededLowAlt)
mlr3::mlr_measures$add("regr.nightsneededrtt",      MeasureRegrMigrationNightsNeededRelToTruth)
mlr3::mlr_measures$add("regr.nightsneededlowaltrtt",MeasureRegrMigrationNightsNeededLowAltRelToTruth)
