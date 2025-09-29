#' Create a wedge-shaped buffer
#'
#' Construct a wedge-shaped polygon around a single point, defined by a radius
#' and central angle. This is useful for creating directional buffers (e.g.
#' around weather radars or observation sites) where only a sector of a circle
#' is of interest.
#'
#' The implementation is adapted from the `buffeRs` package (now archived on
#' CRAN), see <https://github.com/tlhenvironment/buffeRs>.
#'
#' @param point A single point of class `sf` with geometry type `POINT`. Must
#'   contain exactly one feature.
#' @param radius Numeric; radius of the buffer in meters.
#' @param degree Numeric; central bearing of the wedge in degrees clockwise from
#'   north. Must be between 0 and 360.
#' @param degree_width Numeric; half-width of the wedge in degrees. Must be
#'   between 0 and 360. Values below 1 are reset to 1 with a warning.
#'
#' @return An object of class `sfc_POLYGON` containing the wedge-shaped buffer.
#'
#' @details
#' The wedge is created by drawing points at regular angular intervals along
#' the arc defined by `degree ± degree_width`, projecting them at distance
#' `radius` from the center point, and then taking the convex hull. The center
#' point is included to ensure the wedge closes correctly.
#'
#' @examples
#' library(sf)
#'
#' # define a point
#' pt <- st_sfc(st_point(c(1, 2)), crs = 4326) |> st_sf()
#'
#' # create a 200 m wedge centered at 90 degrees (east) with 45-degree width
#' wedge <- buffer_wedge(pt, radius = 200, degree = 90, degree_width = 45)
#'
#' plot(wedge, col = "lightblue")
#' plot(pt, add = TRUE, col = "red", pch = 16)
#'
#' @export

buffer_wedge <- function(point, radius, degree, degree_width) {
  if (!("sf" %in% class(point))) {
    stop("Input one point of class sf")
  }
  if (nrow(point) != 1) {
    stop("Input one point of class sf")
  }
  if (!sf::st_is(point, "POINT")) {
    stop("Input one point of class sf")
  }

  if (!is.numeric(degree) || degree < 0 || degree > 360) {
    stop("Input degree as numeric between 0 and 360")
  }

  if (!is.numeric(degree_width) || degree_width < 0 || degree_width > 360) {
    stop("Input degree_width as numeric between 0 and 360")
  }
  #error handler if degree_width is very small
  if (degree_width < 1) {
    warning("Degree is smaller than 1, set degree to 1")
    degree_width <- 1
  }

  point_coordinates <- sf::st_coordinates(point)

  angles <- c(degree - degree_width, degree + degree_width)

  pts <- lapply(seq(angles[1], angles[2], by = 0.05), function(x) {
    destPoint(point_coordinates, b = x, d = radius)
  })

  pts_df <- do.call(rbind.data.frame, pts)
  colnames(pts_df) <- c("x", "y")
  pts_df[nrow(pts_df) + 1, ] <- c(point_coordinates[1], point_coordinates[2])

  #convert to sf
  pts_sf <- sf::st_as_sf(pts_df, coords = c("x", "y"), crs = sf::st_crs(point))

  ##create the convex hull
  wedge_sf <- sf::st_convex_hull(sf::st_union(pts_sf))
  wedge_sf <- sf::st_sf(geometry = wedge_sf)

  return(wedge_sf)
}
