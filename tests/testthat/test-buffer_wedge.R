test_that("buffer_wedge returns a polygon", {
  pt <- sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326) |> sf::st_sf()
  wedge <- buffer_wedge(pt, radius = 1000, degree = 90, degree_width = 45)

  expect_s3_class(wedge, "sf")
  expect_equal(length(wedge), 1) # one feature
  expect_equal(sf::st_crs(wedge), sf::st_crs(pt))
  expect_true(sf::st_is_valid(wedge))
})

test_that("invalid inputs throw errors", {
  pt <- sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326) |> sf::st_sf()

  # wrong class
  expect_error(
    buffer_wedge(matrix(1:2, ncol = 2), 100, 90, 45),
    "Input one point"
  )

  # multiple points
  pts <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 4326) |>
    sf::st_sf()
  expect_error(buffer_wedge(pts, 100, 90, 45), "Input one point")

  # wrong geometry type
  line <- sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(1, 1))), crs = 4326) |>
    sf::st_sf()
  expect_error(buffer_wedge(line, 100, 90, 45), "Input one point")

  # invalid degrees
  expect_error(buffer_wedge(pt, 100, -10, 45), "between 0 and 360")
  expect_error(buffer_wedge(pt, 100, 370, 45), "between 0 and 360")

  # invalid degree_width
  expect_error(buffer_wedge(pt, 100, 90, -5), "between 0 and 360")
})

test_that("small degree_width triggers a warning and resets", {
  pt <- sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326) |> sf::st_sf()

  expect_warning(
    wedge <- buffer_wedge(pt, 1000, 90, 0.5),
    "Degree is smaller than 1"
  )
  expect_s3_class(wedge, "sf")
})
