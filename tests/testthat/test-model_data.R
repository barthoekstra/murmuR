# Integration tests for model_data.R
# All tests are skipped unless annotated track data is available.

# ---------------------------------------------------------------------------
# season_datetimes() — unit test (no data required)
# ---------------------------------------------------------------------------

test_that("season_datetimes returns a data.table with tidx and datetime", {
  dt <- season_datetimes(2020L, "autumn")

  expect_s3_class(dt, "data.table")
  expect_true("tidx" %in% names(dt))
  expect_true("datetime" %in% names(dt))
  expect_true(inherits(dt$datetime, "POSIXct"))
})

test_that("season_datetimes tidx is sequential from 1", {
  dt <- season_datetimes(2020L, "autumn")
  expect_equal(dt$tidx[1L], 1L)
  expect_equal(diff(dt$tidx), rep(1L, nrow(dt) - 1L))
})

test_that("season_datetimes autumn spans Aug–Nov", {
  dt <- season_datetimes(2020L, "autumn")
  expect_equal(min(dt$datetime), as.POSIXct("2020-08-01 00:00:00", tz = "UTC"))
  # Last hour should be 2020-11-30 23:00 (i.e. before 2020-12-01 00:00)
  expect_true(max(dt$datetime) >= as.POSIXct("2020-11-30 00:00:00", tz = "UTC"))
  expect_true(max(dt$datetime) <  as.POSIXct("2020-12-01 00:00:00", tz = "UTC"))
})

test_that("season_datetimes spring spans Feb–May", {
  dt <- season_datetimes(2020L, "spring")
  expect_equal(min(dt$datetime), as.POSIXct("2020-02-01 00:00:00", tz = "UTC"))
  expect_true(max(dt$datetime) >= as.POSIXct("2020-05-30 00:00:00", tz = "UTC"))
  expect_true(max(dt$datetime) <  as.POSIXct("2020-06-01 00:00:00", tz = "UTC"))
})

# ---------------------------------------------------------------------------
# load_instantaneous_conditions() — integration test
# ---------------------------------------------------------------------------

test_that("load_instantaneous_conditions returns a keyed data.table", {
  skip_if_no_data()
  skip_if_not(
    file.exists(murmuR_path(
      "processed/tracks/radar_annotated_seasons/nlhrw/nlhrw_2017_autumn_sl_instant.RDS"
    )),
    "Annotated track data not available"
  )

  result <- load_instantaneous_conditions("nlhrw", 2017L, "autumn")

  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0L)
  expect_true("tidx" %in% names(result))
  expect_true("bird" %in% names(result))
})

# ---------------------------------------------------------------------------
# load_radar_vpts() — integration test
# ---------------------------------------------------------------------------

test_that("load_radar_vpts returns a data.table with height and datetime", {
  skip_if_no_data()
  skip_if_not(
    file.exists(murmuR_path("vpts/nlhrw/nlhrw_2017_autumn.RDS")),
    "VPTS data not available"
  )

  result <- load_radar_vpts("nlhrw", 2017L, "autumn")

  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0L)
  expect_true("height" %in% names(result))
  expect_true("datetime" %in% names(result))
})
