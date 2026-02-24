make_mock_tracks <- function(
  timesteps = 3,
  nbirds = 2,
  speeds = FALSE,
  directions = FALSE,
  datetime = FALSE
) {
  mock <- list(
    trajectories = array(
      data = seq_len(timesteps * nbirds * 2),
      dim = c(timesteps, nbirds, 2)
    ),
    states = matrix(
      data = seq_len(timesteps * nbirds) * 10,
      nrow = timesteps,
      ncol = nbirds
    )
  )

  if (speeds) {
    mock$groundspeeds <- matrix(
      data = rep(1:timesteps, nbirds),
      nrow = timesteps,
      ncol = nbirds
    )
  }

  if (directions) {
    mock$directions <- matrix(
      data = rep(seq(90, by = 45, length.out = timesteps), nbirds),
      nrow = timesteps,
      ncol = nbirds
    )
  }

  if (datetime) {
    mock$time <- seq(
      as.POSIXct("2024-08-01 00:00:00", tz = "UTC"),
      by = 60,
      length.out = timesteps
    )
    mock$time <- as.POSIXct(mock$time, tz = "UTC")
  }

  mock
}

test_that("basic conversion works", {
  mock <- make_mock_tracks(timesteps = 2, nbirds = 1)
  dt <- raw_tracks_to_datatable(mock)

  expect_s3_class(dt, "data.table")
  expect_named(dt, c("tidx", "bird", "x", "y", "state"))
  expect_equal(nrow(dt), 2)
  expect_equal(unique(dt$bird), 1)
  expect_equal(unique(dt$tidx), 1:2)
})

test_that("multiple birds and timesteps handled correctly", {
  mock <- make_mock_tracks(timesteps = 3, nbirds = 2)
  dt <- raw_tracks_to_datatable(mock)

  expect_equal(nrow(dt), 3 * 2)
  expect_setequal(unique(dt$bird), 1:2)
  expect_setequal(unique(dt$tidx), 1:3)
})

test_that("optional groundspeeds are added if present", {
  mock <- make_mock_tracks(
    timesteps = 2,
    nbirds = 2,
    speeds = TRUE
  )
  dt <- raw_tracks_to_datatable(mock, groundspeeds = TRUE)

  expect_true("groundspeed" %in% names(dt))
  expect_equal(nrow(dt), 4)
})

test_that("optional directions are added if present", {
  mock <- make_mock_tracks(timesteps = 2, nbirds = 2, directions = TRUE)
  dt <- raw_tracks_to_datatable(mock, directions = TRUE)

  expect_true("direction" %in% names(dt))
  expect_equal(nrow(dt), 4)
})

test_that("optional datetimes are added if present", {
  mock <- make_mock_tracks(timesteps = 2, nbirds = 2, datetime = TRUE)
  dt <- raw_tracks_to_datatable(mock)

  expect_true("datetime" %in% names(dt))
  expect_equal(nrow(dt), 4)
})

test_that("warning if directions and/or speeds requested but not present", {
  mock <- make_mock_tracks(timesteps = 2, nbirds = 2)
  expect_warning(raw_tracks_to_datatable(mock, directions = TRUE))
  expect_warning(raw_tracks_to_datatable(mock, groundspeeds = TRUE))
})

test_that("bind_tracks works with equal nbirds", {
  sim1 <- make_mock_tracks(timesteps = 3, nbirds = 2)
  sim2 <- make_mock_tracks(timesteps = 3, nbirds = 2)

  combined <- bind_tracks(list(sim1, sim2))

  expect_s3_class(combined, "data.table")
  expect_true("sim_id" %in% names(combined))

  # 3 timesteps * 2 birds * 2 sims = 12 rows
  expect_equal(nrow(combined), 12)

  # Bird IDs should be unique across sims
  expect_equal(length(unique(combined$bird)), 4)
  expect_setequal(combined$bird, 1:4)

  # Sim IDs should be 1 and 2
  expect_setequal(combined$sim_id, 1:2)
})

test_that("bind_tracks works with unequal nbirds", {
  sim1 <- make_mock_tracks(timesteps = 2, nbirds = 3)
  sim2 <- make_mock_tracks(timesteps = 2, nbirds = 2)

  combined <- bind_tracks(list(sim1, sim2))

  # 2*3 + 2*2 = 10 rows
  expect_equal(nrow(combined), 10)

  # Bird IDs should be unique and contiguous
  expect_setequal(combined$bird, 1:5)

  # Sim IDs should be 1 and 2
  expect_setequal(combined$sim_id, 1:2)
})

test_that("bind_tracks works with single simulation", {
  sim1 <- make_mock_tracks(timesteps = 3, nbirds = 2)

  combined <- bind_tracks(list(sim1))

  # Bird IDs should be unchanged (1:2)
  expect_setequal(combined$bird, 1:2)
  expect_setequal(combined$sim_id, 1)
})

test_that("bind_tracks works with single bird per sim", {
  sim1 <- make_mock_tracks(timesteps = 2, nbirds = 1)
  sim2 <- make_mock_tracks(timesteps = 2, nbirds = 1)

  combined <- bind_tracks(list(sim1, sim2))

  # Two birds total
  expect_equal(length(unique(combined$bird)), 2)
  expect_setequal(combined$bird, 1:2)
})

test_that("max bird ID equals total birds across simulations", {
  sims <- list(
    make_mock_tracks(timesteps = 2, nbirds = 3),
    make_mock_tracks(timesteps = 2, nbirds = 5),
    make_mock_tracks(timesteps = 2, nbirds = 2)
  )

  combined <- bind_tracks(sims)
  expect_equal(max(combined$bird), 10)
  expect_equal(length(unique(combined$bird)), 10)
})

# ---------------------------------------------------------------------------
# intersect_tracks()
# ---------------------------------------------------------------------------

make_track_dt <- function() {
  # 3 birds: bird 1 passes through [0,1]x[0,1], birds 2-3 do not
  data.table::data.table(
    bird = c(rep(1L, 3L), rep(2L, 3L), rep(3L, 3L)),
    x    = c(0.5, 0.5, 0.5,   5.0, 5.0, 5.0,   10.0, 10.0, 10.0),
    y    = c(0.5, 0.5, 0.5,   5.0, 5.0, 5.0,   50.0, 50.0, 50.0),
    tidx = rep(1:3, 3L)
  )
}

make_target_polygon <- function() {
  # 1° × 1° box around (0,0)
  poly <- sf::st_polygon(list(rbind(
    c(-0.1, -0.1), c(1.1, -0.1), c(1.1, 1.1), c(-0.1, 1.1), c(-0.1, -0.1)
  )))
  sf::st_sf(geometry = sf::st_sfc(poly, crs = 4326))
}

test_that("intersect_tracks returns only birds inside polygon", {
  tracks  <- make_track_dt()
  polygon <- make_target_polygon()

  result <- intersect_tracks(tracks, polygon)

  expect_s3_class(result, "data.table")
  expect_setequal(unique(result$bird), 1L)
  expect_equal(nrow(result), 3L)
})

test_that("intersect_tracks returns empty data.table when no birds match", {
  tracks  <- make_track_dt()
  # Polygon far from any track point
  far_poly <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(
      c(80, 80), c(81, 80), c(81, 81), c(80, 81), c(80, 80)
    ))),
    crs = 4326
  ))

  result <- intersect_tracks(tracks, far_poly)
  expect_s3_class(result, "data.table")
  expect_equal(nrow(result), 0L)
})

test_that("intersect_tracks keeps all rows for matching birds", {
  tracks  <- make_track_dt()
  polygon <- make_target_polygon()
  result  <- intersect_tracks(tracks, polygon)

  # All 3 timesteps for bird 1 should be present
  expect_equal(nrow(result[bird == 1L]), 3L)
})

test_that("intersect_tracks preserves original columns", {
  tracks  <- make_track_dt()
  polygon <- make_target_polygon()
  result  <- intersect_tracks(tracks, polygon)
  expect_setequal(names(result), names(tracks))
})

# ---------------------------------------------------------------------------
# aggregate_tracks()
# ---------------------------------------------------------------------------

test_that("aggregate_tracks binds RDS files and writes output", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  dt1 <- data.table::data.table(bird = 1L, x = 1.0, y = 2.0)
  dt2 <- data.table::data.table(bird = 2L, x = 3.0, y = 4.0)
  f1  <- file.path(tmp_dir, "chunk1.rds")
  f2  <- file.path(tmp_dir, "chunk2.rds")
  saveRDS(dt1, f1)
  saveRDS(dt2, f2)

  out <- file.path(tmp_dir, "combined.rds")
  aggregate_tracks(c(f1, f2), out)

  expect_true(file.exists(out))
  combined <- readRDS(out)
  expect_s3_class(combined, "data.table")
  expect_equal(nrow(combined), 2L)
  expect_setequal(combined$bird, 1:2)
})

test_that("aggregate_tracks skips if output exists and overwrite = FALSE", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  dt1 <- data.table::data.table(bird = 1L)
  f1  <- file.path(tmp_dir, "chunk1.rds")
  saveRDS(dt1, f1)

  out <- file.path(tmp_dir, "out.rds")
  saveRDS(data.table::data.table(bird = 99L), out)  # pre-existing file

  expect_message(aggregate_tracks(c(f1), out, overwrite = FALSE))
  # Should not overwrite: bird column should still be 99
  expect_equal(readRDS(out)$bird, 99L)
})

test_that("aggregate_tracks overwrites when overwrite = TRUE", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  dt1 <- data.table::data.table(bird = 1L)
  f1  <- file.path(tmp_dir, "chunk1.rds")
  saveRDS(dt1, f1)

  out <- file.path(tmp_dir, "out.rds")
  saveRDS(data.table::data.table(bird = 99L), out)

  aggregate_tracks(c(f1), out, overwrite = TRUE)
  expect_equal(readRDS(out)$bird, 1L)
})
