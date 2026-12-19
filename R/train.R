#' Run an initial model benchmark
#'
#' Benchmarks a single mlr3 learner on a migration-prediction task using
#' leave-one-year-out cross-validation, scores with all custom measures, and
#' writes the result as an RDS file.
#'
#' @param radar Character string radar code.
#' @param season Character string season.
#' @param sampling Character string sampling strategy. See [create_task()].
#' @param learner An mlr3 `Learner` object. If `NULL`, the Tweedie LightGBM
#'   learner from [make_learners()] is used.
#' @param dataset Character string passed to [create_task()]. Defaults to
#'   `"hourly"`.
#'
#' @return `TRUE` invisibly on success, `NULL` if the output file exists.
#'
#' @export
do_init_model_benchmark <- function(radar, season, sampling,
                                    learner = NULL, dataset = "hourly") {
  if (is.null(learner)) learner <- make_learners()$tweedie[[1]]

  message(glue::glue(
    "Initial benchmarking: radar={radar}, season={season}, ",
    "sampling={sampling}, learner={learner$id}"
  ))

  file_out <- murmuR_path(glue::glue(
    "models/benchmarks/bmr_allmodels_{radar}_{season}_{sampling}_{learner$id}.RDS"
  ))

  if (file.exists(file_out)) {
    message(glue::glue("{file_out} already exists, skipping"))
    return(invisible(NULL))
  }

  dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)
  task <- create_task(radar, season, sampling, dataset = dataset)

  years <- unique(task$data(cols = "year")$year)
  cv    <- mlr3::rsmp("cv", folds = length(years))

  design <- mlr3::benchmark_grid(task, learner, cv)

  tictoc::tic("Benchmark run")
  bmr <- mlr3::benchmark(design, store_models = FALSE)
  tictoc::toc()

  bmr_score <- bmr$score(measures = mlr3::msrs(.all_custom_measure_ids()))
  bmr_score$radar    <- radar
  bmr_score$season   <- season
  bmr_score$sampling <- sampling
  bmr_score$learner_id <- learner$id
  bmr_score <- dplyr::select(bmr_score,
                              -dplyr::any_of(c("uhash", "task", "learner",
                                               "resampling", "prediction_test")))

  saveRDS(bmr,       file_out)
  saveRDS(bmr_score, stringr::str_replace(file_out, "\\.RDS$", "_score.RDS"))

  invisible(TRUE)
}

#' Run hyperparameter optimisation (random search)
#'
#' Performs nested cross-validation with random-search HPO for a Tweedie
#' LightGBM learner, writes the `ResampleResult` and score/archive summaries.
#'
#' @param radar Character string radar code.
#' @param season Character string season.
#' @param sampling Character string sampling strategy.
#' @param test Logical. If `TRUE`, use reduced settings for quick testing
#'   (2 evals, 2 inner folds, 3 outer folds). Defaults to `FALSE`.
#' @param rep Integer. Repetition index (changes the random seed and output
#'   file suffix). Defaults to `1`.
#' @param dataset Character string passed to [create_task()]. Defaults to
#'   `"hourly"`.
#'
#' @return `TRUE` invisibly on success, `NULL` if the output file exists.
#'
#' @export
do_hpo <- function(radar, season, sampling, test = FALSE, rep = 1L,
                   dataset = "hourly") {
  if (test) {
    evals        <- 2L; folds_inner <- 2L; folds_outer <- 3L
  } else {
    evals        <- 5L; folds_inner <- 7L; folds_outer <- 8L
  }
  num_threads <- parallel::detectCores() - 1L
  suffix      <- if (test) "test" else paste0("rep", rep)

  file_out <- murmuR_path(glue::glue(
    "models/hpo/fs_twdie_{radar}_{season}_{sampling}_{suffix}.RDS"
  ))
  if (file.exists(file_out)) {
    message(glue::glue("{file_out} already exists, skipping"))
    return(invisible(NULL))
  }
  dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)

  task <- create_task(radar, season, sampling, dataset = dataset)

  sel_file <- murmuR_path(glue::glue(
    "models/hpo/fs_selected_top_features_{radar}_{season}_{sampling}.RDS"
  ))
  task$select(readRDS(sel_file))
  if (!"height" %in% task$feature_names) stop("Feature selection likely incorrect -- 'height' missing")

  learner <- mlr3::lrn(
    "regr.lightgbm",
    objective           = "tweedie",
    verbose             = 1L,
    num_threads         = num_threads,
    tweedie_variance_power = paradox::to_tune(1, 2),
    num_iterations      = paradox::to_tune(1, 3000, logscale = TRUE),
    min_data_in_bin     = paradox::to_tune(1, 10),
    max_bin             = paradox::to_tune(2, 255),
    bagging_fraction    = paradox::to_tune(0.5, 1),
    bagging_freq        = paradox::to_tune(1, 10),
    min_data_in_leaf    = paradox::to_tune(5, 50),
    max_depth           = paradox::to_tune(1, 12),
    num_leaves          = paradox::to_tune(2, 31),
    learning_rate       = paradox::to_tune(1e-4, 1, logscale = TRUE)
  )
  learner$encapsulate("evaluate", fallback = mlr3::lrn("regr.featureless"))

  set.seed(1000L + rep)
  at <- mlr3tuning::auto_tuner(
    learner     = learner,
    tuner       = mlr3tuning::tnr("random_search"),
    resampling  = mlr3::rsmp("cv", folds = folds_inner),
    measure     = mlr3::msr("regr.rmse"),
    term_evals  = evals
  )

  tictoc::tic("HPO Run")
  rr <- mlr3::resample(task, at, mlr3::rsmp("cv", folds = folds_outer), store_models = TRUE)
  tictoc::toc()

  rr_score <- rr$score(measures = mlr3::msrs(.all_custom_measure_ids()))
  rr_score |>
    dplyr::mutate(radar = radar, season = season, sampling = sampling) |>
    dplyr::select(-dplyr::any_of(c("task", "learner", "resampling", "prediction_test"))) |>
    saveRDS(stringr::str_replace(file_out, "\\.RDS$", "_score.RDS"))

  mlr3tuning::extract_inner_tuning_results(rr) |>
    dplyr::mutate(radar = radar, season = season, sampling = sampling) |>
    saveRDS(stringr::str_replace(file_out, "\\.RDS$", "_tuning_results.RDS"))

  mlr3tuning::extract_inner_tuning_archives(rr) |>
    dplyr::mutate(radar = radar, season = season, sampling = sampling) |>
    dplyr::select(-dplyr::any_of("resample_result")) |>
    saveRDS(stringr::str_replace(file_out, "\\.RDS$", "_tuning_archives.RDS"))

  best_params <- mlr3tuning::extract_inner_tuning_results(rr)[which.min(regr.rmse)]$learner_param_vals[[1]]
  saveRDS(best_params, stringr::str_replace(file_out, "\\.RDS$", "_best_params_rmse.RDS"))

  saveRDS(rr, file_out)
  invisible(TRUE)
}

#' Run Bayesian hyperparameter optimisation (MBO)
#'
#' Performs nested cross-validation with mlr3mbo-based HPO for a Tweedie
#' LightGBM learner, optimising for a user-specified metric.
#'
#' @param radar Character string radar code.
#' @param season Character string season.
#' @param sampling Character string sampling strategy.
#' @param metric Character string mlr3 measure id to optimise, e.g.
#'   `"regr.rmse"` or `"regr.peaknights"`.
#' @param test Logical. Reduced settings for quick testing. Defaults to `FALSE`.
#' @param dataset Character string passed to [create_task()]. Defaults to
#'   `"hourly"`.
#'
#' @return `TRUE` invisibly on success, `NULL` if the output file exists.
#'
#' @export
do_hpo_mbo <- function(radar, season, sampling, metric,
                        test = FALSE, dataset = "hourly") {
  if (test) {
    evals <- 1L; folds_inner <- 2L; folds_outer <- 3L; num_threads <- parallel::detectCores() - 1L
  } else {
    evals <- 50L; folds_inner <- 7L; folds_outer <- 8L; num_threads <- 31L
  }

  message(glue::glue(
    "Starting MBO HPO: radar={radar}, season={season}, ",
    "sampling={sampling}, metric={metric}, cores={num_threads}"
  ))

  file_out <- murmuR_path(glue::glue(
    "models/hpo_mbo/fs_twdie_{radar}_{season}_{sampling}_{metric}_tuning_archives.RDS"
  ))
  if (file.exists(file_out)) {
    message(glue::glue("{file_out} already exists, skipping"))
    return(invisible(NULL))
  }
  dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)

  task <- create_task(radar, season, sampling, dataset = dataset)
  task$select(readRDS(murmuR_path(glue::glue(
    "models/hpo/fs_selected_top_features_{radar}_{season}_{sampling}.RDS"
  ))))
  if (!"height" %in% task$feature_names) stop("'height' missing from features")

  learner <- mlr3::lrn(
    "regr.lightgbm",
    objective      = "tweedie", verbose = 1L, num_threads = num_threads,
    tweedie_variance_power = paradox::to_tune(1, 2),
    bagging_freq   = 1L,
    bagging_fraction = paradox::to_tune(0.5, 0.9),
    min_data_in_leaf = paradox::to_tune(5, 50),
    num_leaves     = paradox::to_tune(5, 50),
    num_iterations = paradox::to_tune(100, 2500, logscale = TRUE),
    learning_rate  = paradox::to_tune(1e-3, 0.1, logscale = TRUE)
  )
  learner$encapsulate("evaluate", fallback = mlr3::lrn("regr.featureless"))

  set.seed(1000L)
  tictoc::tic("MBO HPO Run")
  rr <- mlr3tuning::tune_nested(
    tuner             = mlr3tuning::tnr("mbo"),
    task              = task,
    learner           = learner,
    inner_resampling  = mlr3::rsmp("cv", folds = folds_inner),
    outer_resampling  = mlr3::rsmp("cv", folds = folds_outer),
    measure           = mlr3::msr(metric),
    term_evals        = evals,
    term_time         = 60000L
  )
  tictoc::toc()

  rr_score <- rr$score(measures = mlr3::msrs(.all_custom_measure_ids()))
  rr_score |>
    dplyr::mutate(radar = radar, season = season, sampling = sampling, metric = metric) |>
    dplyr::select(-dplyr::any_of(c("task", "learner", "resampling", "prediction_test"))) |>
    saveRDS(stringr::str_replace(file_out, "\\.RDS$", "_score.RDS"))

  results <- mlr3tuning::extract_inner_tuning_results(rr)
  results |>
    dplyr::mutate(radar = radar, season = season, sampling = sampling, metric = metric) |>
    dplyr::rename(dplyr::any_of(c(regr.rsq = "rsq"))) |>
    saveRDS(stringr::str_replace(file_out, "\\.RDS$", "_tuning_results.RDS"))

  mlr3tuning::extract_inner_tuning_archives(rr) |>
    dplyr::mutate(radar = radar, season = season, sampling = sampling, metric = metric) |>
    dplyr::select(-dplyr::any_of("resample_result")) |>
    saveRDS(file_out)

  tryCatch({
    best_idx <- if (metric == "regr.rmse") which.min(results[[metric]]) else which.max(results[[metric]])
    saveRDS(results$learner_param_vals[[best_idx]],
            stringr::str_replace(file_out, "\\.RDS$",
                                 paste0("_best_params_", metric, ".RDS")))
  }, error = function(e) message("Could not extract best params: ", e$message))

  invisible(TRUE)
}

#' Run recursive feature elimination
#'
#' Performs recursive feature elimination (RFE) for a given learner /
#' radar / season / sampling combination, aggregating by rank. Results are
#' saved as RDS files.
#'
#' @param learner An mlr3 `Learner` object.
#' @param radar Character string radar code.
#' @param season Character string season.
#' @param sampling Character string sampling strategy.
#' @param test Logical. Reduced settings. Defaults to `FALSE`.
#' @param dataset Character string passed to [create_task()]. Defaults to
#'   `"hourly"`.
#'
#' @return `TRUE` invisibly on success, `NULL` if the output file exists.
#'
#' @export
do_fs <- function(learner, radar, season, sampling, test = FALSE,
                  dataset = "hourly") {
  file_out <- murmuR_path(glue::glue(
    "models/feature_selection/fs_{learner$id}_{radar}_{season}_{sampling}.RDS"
  ))
  if (file.exists(file_out)) {
    message(glue::glue("{file_out} already exists, skipping"))
    return(invisible(NULL))
  }
  dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)

  message(glue::glue(
    "Feature selection: learner={learner$id}, radar={radar}, ",
    "season={season}, sampling={sampling}"
  ))

  task <- create_task(radar, season, sampling, dataset = dataset)

  tictoc::tic(glue::glue("Feature selection: {learner$id} {radar} {season} {sampling}"))
  set.seed(42L)
  instance <- run_rfe(task, learner, seed = NULL)
  tictoc::toc()

  saveRDS(instance, file_out)

  archive <- instance$archive$benchmark_result$aggregate(
    measures = mlr3::msrs(.all_custom_measure_ids())
  )
  archive$radar    <- radar
  archive$season   <- season
  archive$sampling <- sampling

  featureinfo <- data.table::as.data.table(instance$archive)[, c("importance", "features", "n_features")]
  archive <- cbind(archive, featureinfo)[, -c("resample_result"), with = FALSE]

  saveRDS(archive, stringr::str_replace(file_out, "feature_selection/", "feature_selection/summarised/"))

  invisible(TRUE)
}

#' Run recursive feature elimination on a training task
#'
#' Uses the same year-grouped resampling as [do_fs()]. Pass only the training
#' years when selecting predictors for a held-out year.
#'
#' @param task An mlr3 regression task with `year` as its grouping variable.
#' @param learner An mlr3 learner with feature importance.
#' @param keep_models Keep fitted models from earlier elimination steps.
#' @param seed Seed for breaking ties in predictor ranks. Use `NULL` to
#'   continue the random sequence used for the year split, as in [do_fs()].
#'
#' @return The optimised mlr3fselect instance, including its archive.
#' @export
run_rfe <- function(task, learner, keep_models = TRUE, seed = 42L) {
  optimizer <- mlr3fselect::fs("rfe",
    n_features     = 5L,
    feature_fraction = 0.8,
    aggregation    = "rank"
  )

  years <- unique(task$data(cols = "year")$year)
  cv    <- mlr3::rsmp("cv", folds = length(years))

  # After ranking the predictors, the next fit only needs their names.
  callbacks <- if (!keep_models) {
    list(mlr3fselect::callback_batch_fselect(
      "discard_models",
      on_optimizer_before_eval = function(callback, context) {
        bmr <- context$instance$archive$benchmark_result
        if (!is.null(bmr) && length(bmr$uhashes)) bmr$discard(models = TRUE)
        gc(verbose = FALSE)
      }
    ))
  }
  instance <- mlr3fselect::fsi(
    task       = task,
    learner    = learner,
    resampling = cv,
    measures   = mlr3::msr("regr.rmse"),
    terminator = mlr3tuning::trm("none"),
    callbacks  = callbacks
  )

  if (!is.null(seed)) set.seed(seed)
  optimizer$optimize(instance)
  instance
}

# ---------------------------------------------------------------------------
# Internal helper -- measure IDs list
# ---------------------------------------------------------------------------

#' @keywords internal
.all_custom_measure_ids <- function() {
  list(
    "regr.rmse", "regr.rsq",
    "regr.peaknights",    "regr.peaknightslowalt",
    "regr.propmig",       "regr.propmiglowalt",
    "regr.propmigrtt",    "regr.propmiglowaltrtt",
    "regr.peakhours",     "regr.peakhourslowalt",
    "regr.nightsneeded",  "regr.nightsneededlowalt",
    "regr.nightsneededrtt", "regr.nightsneededlowaltrtt"
  )
}
