make_mock_tracks <- function(
  timesteps = 3,
  nbirds = 2,
  speeds = FALSE,
  directions = FALSE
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

test_that("warning if directions and/or speeds requested but not present", {
  mock <- make_mock_tracks(timesteps = 2, nbirds = 2)
  expect_warning(raw_tracks_to_datatable(mock, directions = TRUE))
  expect_warning(raw_tracks_to_datatable(mock, groundspeeds = TRUE))
})
