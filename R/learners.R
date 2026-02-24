#' Build the full LightGBM learner list
#'
#' Creates a named list of mlr3 LightGBM learners covering all combinations of
#' 6 objectives × 5 target transformations (30 learners total).
#'
#' **Objectives:** `regression`, `regression_l1`, `poisson`, `quantile`,
#' `tweedie`, `gamma`.
#'
#' **Target transformations:** identity (no transform), log10, natural log,
#' cube root, square root.
#'
#' Gamma learners use a `+1` shift (applied before training, reversed after
#' prediction) to ensure non-negative targets; the sqrt/cbrt gamma transforms
#' propagate this shift consistently.
#'
#' @param nthreads Integer. Number of CPU threads for LightGBM. Defaults to
#'   `parallel::detectCores() - 1`.
#' @param verbosity Integer. LightGBM verbosity level. Defaults to `1`.
#'
#' @return A named list with elements `regression`, `regression_l1`,
#'   `poisson`, `quantile`, `tweedie`, `gamma`. Each element is itself a list
#'   of five mlr3 learner objects (one per transformation).
#'
#' @export
make_learners <- function(
  nthreads  = parallel::detectCores() - 1L,
  verbosity = 1L
) {
  base_args <- list(verbose = verbosity, num_threads = nthreads)

  # Base learners (one per objective)
  objectives <- c("regression", "regression_l1", "poisson",
                  "quantile", "tweedie", "gamma")
  ids        <- c("lgbm_regr", "lgbm_regrl1", "lgbm_poiss",
                  "lgbm_quant", "lgbm_twdie", "lgbm_gamma")

  base_lrns <- mapply(
    function(obj, id) {
      do.call(mlr3::lrn, c(list("regr.lightgbm", objective = obj, id = id), base_args))
    },
    objectives, ids,
    SIMPLIFY = FALSE
  )
  names(base_lrns) <- ids

  # Gamma needs a +1 shift on the identity learner to keep targets positive
  base_lrns$lgbm_gamma <- mlr3::as_learner(
    mlr3pipelines::ppl(
      "targettrafo",
      graph              = base_lrns$lgbm_gamma,
      id_prefix          = "plusone",
      targetmutate.trafo    = function(x) x + 1,
      targetmutate.inverter = function(x) list(response = x$response - 1)
    )
  )

  # ---------------------------------------------------------------------------
  # Target transformation factory
  # ---------------------------------------------------------------------------
  make_trafo <- function(base_lrn, id_prefix, trafo, inverter,
                         trafo_gamma = NULL, inverter_gamma = NULL) {
    is_gamma  <- grepl("gamma", base_lrn$id)
    tr        <- if (is_gamma && !is.null(trafo_gamma))    trafo_gamma    else trafo
    inv       <- if (is_gamma && !is.null(inverter_gamma)) inverter_gamma else inverter

    mlr3::as_learner(
      mlr3pipelines::ppl(
        "targettrafo",
        graph              = base_lrn,
        id_prefix          = id_prefix,
        targetmutate.trafo    = tr,
        targetmutate.inverter = inv
      )
    )
  }

  transforms <- list(
    log10 = list(
      trafo         = function(x) log10(x + 1),
      inverter      = function(x) list(response = 10^x$response - 1),
      trafo_gamma   = NULL,
      inverter_gamma = NULL
    ),
    log   = list(
      trafo         = function(x) log(x + 1),
      inverter      = function(x) list(response = exp(x$response) - 1),
      trafo_gamma   = NULL,
      inverter_gamma = NULL
    ),
    cbrt  = list(
      trafo         = function(x) x^(1/3),
      inverter      = function(x) list(response = x$response^3),
      trafo_gamma   = function(x) (x + 1)^(1/3),
      inverter_gamma = function(x) list(response = x$response^3 - 1)
    ),
    sqrt  = list(
      trafo         = function(x) sqrt(x),
      inverter      = function(x) list(response = x$response^2),
      trafo_gamma   = function(x) sqrt(x + 1),
      inverter_gamma = function(x) list(response = x$response^2 - 1)
    )
  )

  # Build one list per objective with 5 learners (identity + 4 transforms)
  learners_list <- lapply(seq_along(base_lrns), function(i) {
    base   <- base_lrns[[i]]
    trafo_lrns <- lapply(seq_along(transforms), function(j) {
      nm <- names(transforms)[[j]]
      tr <- transforms[[j]]
      make_trafo(base, nm, tr$trafo, tr$inverter,
                 tr$trafo_gamma, tr$inverter_gamma)
    })
    c(list(base), trafo_lrns)
  })

  names(learners_list) <- objectives
  learners_list
}
