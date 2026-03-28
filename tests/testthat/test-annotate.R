test_that("get_lonlat_indices finds correct indices", {
  lon <- seq(-20, 20, 1)
  lat <- seq(30, 60, 1)
  bbox <- c(-10, 35, 10, 45)

  idx <- get_lonlat_indices(lon, lat, bbox)

  expect_equal(idx$lon_start, which(lon == -10))
  expect_equal(idx$lon_count, length(seq(-10, 10, 1)))
  expect_equal(idx$lat_start, which(lat == 35))
  expect_equal(idx$lat_count, length(seq(35, 45, 1)))
})

test_that("build_ncsub builds correct matrices", {
  # With pressure level
  ncsub <- build_ncsub(1, 10, 2, 20, TRUE, 850, c(1000, 925, 850, 700))
  expect_equal(nrow(ncsub), 4)
  expect_equal(ncsub[[3, "start"]], 3)

  # With all levels
  ncsub <- build_ncsub(1, 10, 2, 20, TRUE, NULL, c(1000, 925, 850, 700))
  expect_equal(nrow(ncsub), 4)
  expect_true(is.na(ncsub[[3, "count"]]))

  # Without level dimension
  ncsub <- build_ncsub(1, 10, 2, 20, FALSE, NULL, NULL)
  expect_equal(nrow(ncsub), 3)
  expect_true(is.na(ncsub[[3, "count"]]))
})

test_that("bbox_from_tracks returns an sf bbox object", {
  pts <- sf::st_sfc(
    sf::st_point(c(1, 2)),
    sf::st_point(c(3, 4)),
    crs = 4326
  )
  tracks <- sf::st_sf(geometry = pts)

  bbox <- bbox_from_tracks(tracks)

  expect_s3_class(bbox, "bbox")
  expect_equal(sf::st_crs(bbox)$epsg, 4326)
})

test_that("bbox_from_tracks expands bounding box by buffer", {
  pts <- sf::st_sfc(
    sf::st_point(c(0, 0)),
    sf::st_point(c(1, 1)),
    crs = 4326
  )
  tracks <- sf::st_sf(geometry = pts)

  bbox_default <- bbox_from_tracks(tracks)
  bbox_buffered <- bbox_from_tracks(tracks, buffer_deg = 1)

  expect_gt(bbox_default[1], bbox_buffered[1]) # xmin smaller
  expect_gt(bbox_default[2], bbox_buffered[2]) # ymin smaller
  expect_lt(bbox_default[3], bbox_buffered[3]) # xmax larger
  expect_lt(bbox_default[4], bbox_buffered[4]) # ymax larger
})

test_that("buffer_deg = 0 returns the exact bbox", {
  pts <- sf::st_sfc(
    sf::st_point(c(2, 2)),
    sf::st_point(c(3, 3)),
    crs = 4326
  )
  tracks <- sf::st_sf(geometry = pts)

  bbox_no_buffer <- bbox_from_tracks(tracks, buffer_deg = 0)
  bbox_exact <- sf::st_bbox(tracks)

  expect_equal(bbox_no_buffer, bbox_exact)
})

# ---------------------------------------------------------------------------
# tracks_as_sf()
# ---------------------------------------------------------------------------

test_that("tracks_as_sf converts data.table with x/y to sf", {
  dt <- data.table::data.table(x = c(5.1, 5.2), y = c(51.8, 51.9), val = 1:2)
  result <- tracks_as_sf(dt)

  expect_s3_class(result, "sf")
  expect_true("x" %in% names(result))  # x preserved
  expect_true("y" %in% names(result))  # y preserved
  expect_equal(sf::st_crs(result)$epsg, 4326L)
  expect_equal(nrow(result), 2L)
})

test_that("tracks_as_sf preserves all non-geometry columns", {
  dt <- data.table::data.table(x = 5.0, y = 52.0, a = "foo", b = 42L)
  result <- tracks_as_sf(dt)
  expect_true(all(c("a", "b") %in% names(result)))
})

# ---------------------------------------------------------------------------
# annotate_ecmwf_windowed() — integration test (skipped without data)
# ---------------------------------------------------------------------------

test_that("annotate_ecmwf_windowed returns sf with stp_ prefix columns", {
  skip_if_no_data()
  skip_if_not(
    dir.exists(murmuR_path("processed/ecmwf-era5-singlelevels")),
    "Windowed ECMWF data not available"
  )

  # Use a tiny synthetic track within the processed data period
  dt <- data.table::data.table(
    bird     = 1L,
    tidx     = 1:5,
    x        = rep(5.14, 5L),
    y        = rep(51.84, 5L),
    state    = 0L,
    datetime = seq(
      as.POSIXct("2017-10-15 00:00:00", tz = "UTC"),
      by = 3600,
      length.out = 5L
    )
  )

  result <- annotate_ecmwf_windowed(dt, year = 2017, month = 10L,
                                    windows = 24L, functions = "sum")
  expect_s3_class(result, "sf")
  stp_cols <- grep("^stp_", names(result), value = TRUE)
  expect_true(length(stp_cols) > 0L)
})

# ---------------------------------------------------------------------------
# annotate_lsm() — integration test (skipped without data)
# ---------------------------------------------------------------------------

test_that("annotate_lsm returns sf with lsm column", {
  skip_if_no_data()
  skip_if_not(
    file.exists(murmuR_path("ecmwf-era5-singlelevels/ecmwf-land_sea-mask.nc")),
    "Land-sea mask file not available"
  )

  dt <- data.table::data.table(
    bird     = 1L,
    tidx     = 1:3,
    x        = c(5.0, 5.1, 5.2),
    y        = c(51.8, 51.85, 51.9),
    state    = 0L,
    datetime = seq(
      as.POSIXct("2017-10-15 00:00:00", tz = "UTC"),
      by = 3600,
      length.out = 3L
    )
  )

  result <- annotate_lsm(dt, year = 2017, month = 10L)
  expect_s3_class(result, "data.frame")
  expect_true("inst_lsm" %in% names(result))
})
