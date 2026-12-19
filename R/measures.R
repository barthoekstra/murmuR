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
      dplyr::group_by(night_num, datetime) |>
      dplyr::summarise(
        vid_pred  = sum(response) * 0.05,
        vid_truth = sum(dens)     * 0.05,
        .groups = "drop_last"
      ) |>
      dplyr::summarise(
        vid_sum_pred  = sum(vid_pred),
        vid_sum_truth = sum(vid_truth),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        !!paste0("vid_sum_pred_rank",  suffix) := rank(-vid_sum_pred,  ties.method = "first"),
        !!paste0("vid_sum_truth_rank", suffix) := rank(-vid_sum_truth, ties.method = "first")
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

  # A night with no low-altitude measurements still has a full-profile rank.
  dt |>
    dplyr::left_join(ranks_all, by = "night_num") |>
    dplyr::left_join(ranks_low, by = "night_num")
}

#' Calculate rank-biased overlap for the full list of nights
#'
#' Compare the first night, the first two nights, and so on. Ties are
#' broken chronologically. Both rankings contain the same nights, so the
#' remaining weight after the final comparison has overlap one.
#'
#' @param dt A `data.table` as returned by [add_night_ranks()].
#' @param p Weight of each comparison relative to the preceding one.
#' @return A score from 0 to 100. Identical rankings score 100.
#'   Empty or incomplete rankings return `NA`.
#' @export
calculate_rbo <- function(dt, p = 0.9) {
  stopifnot(length(p) == 1L, p >= 0, p < 1)
  nights <- dt[!duplicated(dt$night_num)]
  if (!nrow(nights) || anyNA(nights$night_num) ||
      anyNA(nights$vid_sum_pred_rank) || anyNA(nights$vid_sum_truth_rank)) {
    return(NA_real_)
  }
  pred  <- order(nights$vid_sum_pred_rank,  nights$night_num)
  truth <- order(nights$vid_sum_truth_rank, nights$night_num)

  depth <- seq_along(pred)
  overlap <- vapply(depth, function(k) {
    length(intersect(pred[seq_len(k)], truth[seq_len(k)])) / k
  }, numeric(1))

  100 * ((1 - p) * sum(p^(depth - 1) * overlap) + p^length(depth))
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

  # One traffic rate per profile. The common time step cancels in the ratio.
  hourly <- dt |>
    dplyr::distinct(datetime, .keep_all = TRUE)
  peak_mt <- function(rank_sym) {
    hourly |>
      dplyr::filter(!!rank_sym <= top) |>
      dplyr::pull(mtr) |>
      sum()
  }

  reference <- if (relative_to_truth) peak_mt(truth_sym) else sum(hourly$mtr)
  peak_mt(pred_sym) / reference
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
    dplyr::summarise(
      vid_pred  = sum(response) * 0.05,
      vid_truth = sum(dens)     * 0.05,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      vid_pred_rank  = rank(-vid_pred,  ties.method = "first"),
      vid_truth_rank = rank(-vid_truth, ties.method = "first")
    ) |>
    dplyr::filter(vid_truth_rank <= top) |>
    dplyr::select(vid_pred_rank, vid_truth_rank)

  sum(peakhours$vid_pred_rank <= top)
}

# ---------------------------------------------------------------------------
# mlr3 custom measure factory + definitions
# ---------------------------------------------------------------------------

#' Create a custom migration measure R6 class
#'
#' Factory function that generates an R6 class inheriting from
#' [mlr3::MeasureRegr]. Eliminates boilerplate across the custom measures.
#'
#' @param id Character. Measure identifier (e.g. `"regr.peaknights"`).
#' @param range Numeric vector of length 2. Valid score range.
#' @param minimize Logical. Whether lower scores are better.
#' @param required_cols Character vector. Column names to request from the task.
#' @param score_fn Function. Receives a `data.table` with the `required_cols`
#'   plus `truth` and `response`, and returns a scalar score.
#'
#' @return An R6 class generator (not an instance).
#'
#' @keywords internal
make_migration_measure <- function(id, range, minimize, required_cols, score_fn) {
  R6::R6Class(
    paste0("MeasureRegr_", id),
    inherit = mlr3::MeasureRegr,
    public = list(
      initialize = function() {
        super$initialize(
          id = id, packages = character(),
          properties = "requires_task", predict_type = "response",
          range = range, minimize = minimize
        )
      }
    ),
    private = list(
      .score = function(prediction, task, ...) {
        dt <- task$data(rows = prediction$row_ids, cols = required_cols)
        dt$truth    <- prediction$data$truth
        dt$response <- prediction$data$response
        score_fn(dt)
      }
    )
  )
}

# Column sets shared across measure definitions
.cols_basic <- c("datetime", "height", "night_num", "dens", "vid")
.cols_mtr   <- c("datetime", "height", "night_num", "dens", "vid", "mtr", "mt")

# Custom measures defined via the factory
.measure_defs <- list(
  list(id = "regr.rbo", range = c(0, 100), minimize = FALSE,
       cols = .cols_basic,
       fn = function(dt) calculate_rbo(add_night_ranks(dt))),
  list(id = "regr.peakhours", range = c(0, 100), minimize = FALSE,
       cols = .cols_basic,
       fn = function(dt) calculate_peak_hours_identified(dt, top = 100, height_cutoff = FALSE)),
  list(id = "regr.peakhourslowalt", range = c(0, 100), minimize = FALSE,
       cols = .cols_basic,
       fn = function(dt) calculate_peak_hours_identified(dt, top = 100, height_cutoff = TRUE)),
  list(id = "regr.peaknights", range = c(0, 10), minimize = FALSE,
       cols = .cols_basic,
       fn = function(dt) calculate_top_nights_identified(add_night_ranks(dt), top = 10, height_cutoff = FALSE)),
  list(id = "regr.peaknightslowalt", range = c(0, 10), minimize = FALSE,
       cols = .cols_basic,
       fn = function(dt) calculate_top_nights_identified(add_night_ranks(dt), top = 10, height_cutoff = TRUE)),
  list(id = "regr.propmig", range = c(0, 1), minimize = FALSE,
       cols = .cols_mtr,
       fn = function(dt) calculate_proportion_migration(add_night_ranks(dt), top = 10, height_cutoff = FALSE)),
  list(id = "regr.propmigrtt", range = c(0, Inf), minimize = FALSE,
       cols = .cols_mtr,
       fn = function(dt) calculate_proportion_migration(add_night_ranks(dt), top = 10, height_cutoff = FALSE, relative_to_truth = TRUE)),
  list(id = "regr.propmiglowalt", range = c(0, 1), minimize = FALSE,
       cols = .cols_mtr,
       fn = function(dt) calculate_proportion_migration(add_night_ranks(dt), top = 10, height_cutoff = TRUE)),
  list(id = "regr.propmiglowaltrtt", range = c(0, Inf), minimize = FALSE,
       cols = .cols_mtr,
       fn = function(dt) calculate_proportion_migration(add_night_ranks(dt), top = 10, height_cutoff = TRUE, relative_to_truth = TRUE)),
  list(id = "regr.nightsneeded", range = c(-Inf, Inf), minimize = TRUE,
       cols = .cols_mtr,
       fn = function(dt) calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5, relative_to_truth = FALSE, height_cutoff = FALSE)),
  list(id = "regr.nightsneededlowalt", range = c(-Inf, Inf), minimize = TRUE,
       cols = .cols_mtr,
       fn = function(dt) calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5, relative_to_truth = FALSE, height_cutoff = TRUE)),
  list(id = "regr.nightsneededrtt", range = c(0, Inf), minimize = FALSE,
       cols = .cols_mtr,
       fn = function(dt) calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5, relative_to_truth = TRUE, height_cutoff = FALSE)),
  list(id = "regr.nightsneededlowaltrtt", range = c(0, Inf), minimize = FALSE,
       cols = .cols_mtr,
       fn = function(dt) calculate_nights_for_prop(add_night_ranks(dt), prop = 0.5, relative_to_truth = TRUE, height_cutoff = TRUE))
)

# Generate R6 class objects and store in a named list for .onLoad() registration
.migration_measures <- stats::setNames(
  lapply(.measure_defs, function(d) {
    make_migration_measure(d$id, d$range, d$minimize, d$cols, d$fn)
  }),
  vapply(.measure_defs, function(d) d$id, character(1))
)

