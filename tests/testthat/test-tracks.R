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
