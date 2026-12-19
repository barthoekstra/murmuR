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

  expect_s3_class(result, "vpts")
  expect_true("height" %in% names(result))
  expect_true("datetime" %in% names(result))
})

test_that("fallback locations supply weather without adding a simulated arrival", {
  birds <- data.table::data.table(bird = 1L, tidx = 2L, state = 1L, radar = TRUE,
                                  x = 5, y = 52, migration = FALSE)
  flight <- data.table::data.table(bird = 1L, tidx = 1:2, inst_u = c(1, 2))
  stopover <- data.table::data.table(bird = 1L, tidx = 1L, stp_t = 3)
  fixed <- data.table::data.table(bird = 1L, tidx = 2L, inst_u = 4, stp_t = 5)
  sample_hour <- function(sims) {
    process_tidx(2L, birds, flight, fixed[, .(bird, tidx, inst_u)],
                 stopover, fixed[, .(bird, tidx, stp_t)], sims)
  }
  fallback <- sample_hour(TRUE)
  expect_equal(fallback$nr_birds, 0)
  expect_equal(fallback$fl_inst_u, 4)
  expect_equal(fallback$stp_t, 5)

  birds <- data.table::rbindlist(list(
    data.table::data.table(bird = 1L, tidx = 1L, state = 0L, radar = FALSE,
                           x = 4, y = 53, migration = TRUE),
    birds[, migration := TRUE]
  ))
  arrival <- sample_hour(TRUE)
  expect_equal(arrival$nr_birds, 1)
  expect_equal(arrival$fl_inst_u, 2)
  expect_equal(arrival$stp_t, 3)
  expect_equal(sample_hour(FALSE)$nr_birds, 0)
})

test_that("3 km files use traffic and ranks for the retained layers", {
  dt <- data.table::data.table(
    datetime = rep(as.POSIXct("2020-04-01", tz = "UTC") + 0:1 * 86400, each = 3),
    height = rep(c(0, 3000, 3050), 2), day_num = 0L, night_num = rep(1:2, each = 3),
    dens = rep(c(NA, 1, 2), 2), solar_elev = -1, interpolated = FALSE,
    vid = rep(c(1, 2), each = 3), mtr = rep(c(10, 20), each = 3),
    mt = rep(c(5, 10), each = 3), mtr_low = 1
  )
  dt <- dt[calculate_night_metrics(dt), on = "datetime"]
  profile <- data.table::data.table(
    datetime = unique(dt$datetime), vid = c(1, 0.5), mtr = c(10, 5), mt = c(5, 2.5)
  )
  dir <- tempfile()
  write_model_data(dt, file.path(dir, "all.parquet"), vpi_3km = profile)

  read <- function(name) nanoparquet::read_parquet(file.path(dir, name))
  expect_equal(read("all.parquet")$mtr, c(10, 10, 20, 20))
  expect_equal(read("all_noninterp.parquet")$period_rank_mtr, c(2, 2, 1, 1))
  short <- read("all_3km.parquet")
  expect_equal(short$height, c(3000, 3000))
  expect_equal(short$mtr, c(10, 5))
  expect_equal(short$mt, c(5, 2.5))
  expect_equal(short$vid, c(1, 0.5))
  expect_equal(short$mtr_low, c(1, 1))
  expect_equal(short$period_rank_mtr, c(1, 2))
  expect_equal(short$period_vid, c(2, 1) / 3)
  expect_equal(read("all_3km_noninterpolated.parquet"), short)

  write_model_data(dt, file.path(dir, "quick.parquet"), quickrun = TRUE, vpi_3km = profile)
  expect_equal(read("quick_3km_noninterpolated.parquet"), short)
})
