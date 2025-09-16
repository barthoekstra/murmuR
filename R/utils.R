#' Convert seconds to hh:mm:ss string
#'
#' @param seconds An numeric number of seconds
#' @return A character vector of the time formatted as "hh:mm:ss"
#' @keywords internal
hms <- function(seconds) {
  seconds <- round(seconds)
  h <- seconds %/% 3600
  m <- seconds %/% 60 %% 60
  s <- seconds %% 60
  sprintf("%02d:%02d:%02d", h, m, s)
}
