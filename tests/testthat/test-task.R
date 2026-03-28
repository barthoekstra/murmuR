# Integration tests for create_task()
# All tests are skipped unless processed model data is available.

test_that("create_task returns a TaskRegr for nlhrw/autumn/dynamic", {
  skip_if_no_data()

  task <- create_task("nlhrw", "autumn", "dynamic")

  expect_true(inherits(task, "TaskRegr"))
  expect_equal(task$target_names, "dens")
  expect_gt(task$nrow, 0L)
})

test_that("create_task task has height in feature names", {
  skip_if_no_data()

  task <- create_task("nlhrw", "autumn", "dynamic")
  expect_true("height" %in% task$feature_names)
})

test_that("create_task excludes non-predictive id columns", {
  skip_if_no_data()

  task <- create_task("nlhrw", "autumn", "dynamic")
  non_pred <- c("tidx", "bird", "sim_id", "mt", "x", "y")
  for (col in non_pred) {
    expect_false(col %in% task$feature_names,
                 label = paste0("'", col, "' should not be a feature"))
  }
})

test_that("create_task groups by year", {
  skip_if_no_data()

  task <- create_task("nlhrw", "autumn", "dynamic")
  # year should be present as a grouping variable (col_roles$group)
  expect_true("year" %in% task$col_roles$group)
})

test_that("create_task errors when no parquet files match", {
  # Without data available, any sampling string should produce a "no files found" error.
  # We set murmuR.data_path to a temp dir to guarantee no files exist.
  old_opt <- getOption("murmuR.data_path")
  options(murmuR.data_path = tempdir())
  on.exit(options(murmuR.data_path = old_opt), add = TRUE)

  expect_error(
    create_task("nlhrw", "autumn", "dynamic"),
    regexp = "No parquet files"
  )
})
