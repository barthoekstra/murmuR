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
