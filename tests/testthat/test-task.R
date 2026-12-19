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

test_that("only dynamic sampling can use simulated arrivals", {
  old <- options(murmuR.data_path = tempfile())
  on.exit(options(old), add = TRUE)
  dir <- murmuR_path("processed/model_data/nlhrw")
  dir.create(dir, recursive = TRUE)
  for (suffix in c("", "_nosims")) {
    file <- sprintf("nlhrw_2019_autumn%s_3km_noninterpolated.parquet", suffix)
    nanoparquet::write_parquet(
      data.frame(year = 2019L, dens = c(1, 2), height = c(50, 100), mtr_low = 10, nr_birds = 2L),
      file.path(dir, file)
    )
  }
  dyn <- create_task("nlhrw", "autumn", "dynamic")
  expect_setequal(dyn$feature_names, c("height", "nr_birds"))
  fixed <- create_task("nlhrw", "autumn", "static_stopover_enroute")
  expect_equal(fixed$feature_names, "height")
})
