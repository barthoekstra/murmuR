test_that("rad/deg conversions are correct", {
  expect_equal(rad2deg(pi), 180)
  expect_equal(deg2rad(180), pi)
})

test_that("uv <-> deg conversions are consistent", {
  uv <- deg2uv(90, 10) # wind from east
  expect_equal(round(uv$u, 6), 10)
  expect_equal(round(uv$v, 6), 0)
  expect_equal(uv2deg(uv$u, uv$v), 90)
})

test_that("clip limits values correctly", {
  expect_equal(clip(5, 0, 10), 5)
  expect_equal(clip(-5, 0, 10), 0)
  expect_equal(clip(15, 0, 10), 10)
})

DummyEnv <- R6::R6Class(
  "DummyEnv",
  public = list(
    bounds = sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 10)),
    dt = 100,
    time = as.POSIXct("2010-10-10") + 0:10,
    wind = function(tidx, lon, lat, pref_dir) list(speed = 10, dir = 45),
    sun = function(tidx, lon, lat) -10 # always night
  )
)

test_that("Bird initializes and resets correctly", {
  env <- DummyEnv$new()
  b <- Bird$new(id = 1, lat = 5, lon = 5, env = env, start_day = 0)

  expect_equal(b$id, 1)
  expect_equal(b$pos, c(5, 5))
  expect_equal(b$state, 0)

  b$reset(2, 3)
  expect_equal(b$pos, c(2, 3))
  expect_equal(b$state, 0)
})

test_that("the wind grid has straight latitude boundaries", {
  # Workers can use spherical geometry even when the main session does not.
  old <- sf::sf_use_s2()
  on.exit(sf::sf_use_s2(old), add = TRUE)
  sf::sf_use_s2(TRUE)
  env <- DummyEnv$new()
  env$bounds <- simulation_area
  b <- Bird$new(id = 1, lat = 40.2, lon = 5, env = env, start_day = 0)
  expect_true(b$check_bounds())
  b$reset(lon = 5, lat = 63.5)
  expect_false(b$check_bounds())
})

test_that("Bird takes steps", {
  env <- DummyEnv$new()
  b <- Bird$new(
    id = 1,
    lat = 5,
    lon = 5,
    env = env,
    start_day = 0,
    target_lat = 2,
    target_lon = 2
  )

  b$groundspeed <- 1
  b$state <- 1
  b$dir_north <- 0

  old_pos <- b$pos
  b$step()
  expect_false(all(b$pos == old_pos))
})

test_that("DataCollection stores trajectories", {
  env <- DummyEnv$new()
  b <- Bird$new(1, 5, 5, env, start_day = 0, target_lat = 2, target_lon = 2)
  b$state <- 1
  dc <- DataCollection$new(env$time, 1, list())

  dc$collect(1, list(b))
  expect_equal(dc$data$states[1, 1], 1)
  expect_equal(dc$data$trajectories[1, 1, ], c(5, 5))
})

test_that("Simulation runs with dummy environment", {
  set.seed(1L)
  env <- DummyEnv$new()
  settings <- list(
    num_birds = 2,
    season = "autumn",
    targetpos = c(lon = 2, lat = 2),
    endogenousheading = 200,
    prefdirstd = 5
  )

  sim <- Simulation$new(env, settings)
  expect_equal(length(sim$birds), 2)

  sim$run(steps = 1:3)
  expect_equal(dim(sim$data$data$states), c(length(env$time), 2))
})

test_that("run_ibm reads the requested pressure level and hourly timestamps", {
  # Calm winds at 850 hPa, southerly winds on the adjacent level.
  file <- tempfile(fileext = ".nc")
  on.exit(unlink(file), add = TRUE)
  dims <- list(
    ncdf4::ncdim_def("longitude", "degrees_east", -10:20),
    ncdf4::ncdim_def("latitude", "degrees_north", 63:40),
    ncdf4::ncdim_def("level", "hPa", c(850, 825)),
    ncdf4::ncdim_def("time", "hours since 2019-10-01 20:00:00", 0:4)
  )
  wind <- array(0, c(31, 24, 2, 5))
  nc <- ncdf4::nc_create(file, lapply(c("u", "v"), function(name) {
    ncdf4::ncvar_def(name, "m/s", dims)
  }))
  ncdf4::ncvar_put(nc, "u", wind)
  wind[, , 2, ] <- 5
  ncdf4::ncvar_put(nc, "v", wind)
  ncdf4::nc_close(nc)

  cohort <- list(name = "cohort1", season = "autumn", endogenous_heading = 215,
                 target_lat = 36, target_lon = -5)
  use_s2 <- sf::sf_use_s2()
  tracks <- suppressMessages(run_ibm(file, cohort, nbirds = 5, randomseed = 42,
                                     pressurelevel = 850, groundspeeds = TRUE))
  expect_equal(unique(tracks$datetime), as.POSIXct("2019-10-01 20:00:00", tz = "UTC") + 0:4 * 3600)
  expect_equal(unique(tracks$groundspeed[tracks$groundspeed > 0]), 10)
  expect_error(run_ibm(file, cohort, nbirds = 1, pressurelevel = 700), "700")
  expect_identical(sf::sf_use_s2(), use_s2)

  old <- options(murmuR.data_path = tempfile())
  on.exit(options(old), add = TRUE)
  dir <- murmuR_path("ecmwf-era5-pressurelevels/2019")
  dir.create(dir, recursive = TRUE)
  file.copy(file, file.path(dir, "201910.nc"))
  set.seed(42)
  files <- run_ibm_pipeline(2019, "autumn", nbirds = 5L, nsims = 2L)
  all_tracks <- data.table::rbindlist(lapply(files, readRDS))
  expect_equal(data.table::uniqueN(all_tracks$bird), 20L)
  expect_equal(anyDuplicated(all_tracks, by = c("tidx", "bird")), 0L)
})

test_that("birds start inside the wind field in both seasons", {
  set.seed(42)
  for (box in list(c(xmin = -10, ymin = 40, xmax = 25, ymax = 65),
                   c(xmin = 2, ymin = 50, xmax = 6, ymax = 54))) {
    for (season in c("autumn", "spring")) {
      xy <- replicate(200, sample_spawn_location(box, season))
      expect_true(all(xy["lon", ] >= box["xmin"] & xy["lon", ] <= box["xmax"]))
      expect_true(all(xy["lat", ] >= box["ymin"] & xy["lat", ] <= box["ymax"]))
    }
  }
})
