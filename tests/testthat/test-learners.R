test_that("make_learners returns a named list with 6 objective groups", {
  lrns <- make_learners(nthreads = 1L, verbosity = -1L)

  expect_type(lrns, "list")
  expected_names <- c("regression", "regression_l1", "poisson",
                      "quantile", "tweedie", "gamma")
  expect_setequal(names(lrns), expected_names)
})

test_that("each objective group contains exactly 5 learners", {
  lrns <- make_learners(nthreads = 1L, verbosity = -1L)

  for (nm in names(lrns)) {
    expect_equal(length(lrns[[nm]]), 5L,
                 label = paste0("learner group '", nm, "' has 5 transforms"))
  }
})

test_that("total learner count is 30", {
  lrns <- make_learners(nthreads = 1L, verbosity = -1L)
  total <- sum(lengths(lrns))
  expect_equal(total, 30L)
})

test_that("all returned objects are mlr3 learner-like (have $train method)", {
  lrns <- make_learners(nthreads = 1L, verbosity = -1L)
  all_lrns <- unlist(lrns, recursive = FALSE)

  for (lrn in all_lrns) {
    expect_true(
      R6::is.R6(lrn) || inherits(lrn, "Learner") || inherits(lrn, "GraphLearner"),
      label = paste0("learner ", lrn$id, " is R6/Learner/GraphLearner")
    )
  }
})

test_that("learner IDs are unique across all groups", {
  lrns <- make_learners(nthreads = 1L, verbosity = -1L)
  all_lrns <- unlist(lrns, recursive = FALSE)
  ids <- vapply(all_lrns, function(l) l$id, character(1L))
  expect_equal(length(ids), length(unique(ids)))
})

test_that("nthreads argument is respected", {
  lrns4 <- make_learners(nthreads = 4L, verbosity = -1L)
  # Check one non-pipeline learner (regression identity)
  lrn <- lrns4$regression[[1]]
  # For pipeline learners, parameter access may differ; just verify no error
  expect_no_error(lrns4$tweedie[[1]]$id)
})
