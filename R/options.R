#' murmuR package options
#'
#' The package reads defaults from the following `options()`:
#'
#' \describe{
#'   \item{`murmuR.ibm_pressurelevel`}{Integer (hPa). Default `850L`.The ERA5
#'   pressure level used to represent typical migrant simulation altitude.}
#'
#'   \item{`murmuR.months_seasons`}{Named list with two integer vectors,
#'   `spring` and `autumn`. Defaults to `list(spring = 2:5, autumn = 8:11)`.}
#'
#'   \item{`murmuR.bird_cohorts`}{Nested list of cohort definitions per season.
#'   Each cohort is a list with `endogenous_heading` (degrees) and
#'   `target_pos` (`list(target_lat, target_lon)`).}
#' }
#'
#' ## How to override
#' Set options for the current session:
#' ```r
#' options(murmuR.ibm_pressurelevel = 925L)
#' ```
#' Or persistently in `~/.Rprofile`:
#' ```r
#' options(
#'   murmuR.ibm_pressurelevel = 925L,
#'   murmuR.months_seasons = list(spring = 4:6, autumn = 9:11)
#' )
#' ```
#'
#' You can also use [murmuR_options()] to view or change them programmatically.
#'
#' @name murmuR-options
#' @aliases murmuR-options

#' Get or set murmuR options
#'
#' A convenience wrapper around [base::options()] that is scoped to murmuR.
#'
#' - Called with no arguments, returns a named list of current murmuR options.
#' - Called with named arguments, sets those options and returns the previous values.
#'
#' @param ... Named options to set, e.g. `ibm_pressurelevel = 925L`.
#'   Names can omit the `murmuR.` prefix.
#' @return A named list of previous values (invisibly when setting).
#' @examples
#' murmuR_options()
#' old <- murmuR_options(ibm_pressurelevel = 925L)
#' murmuR_options(old)  # restore
#' @export
murmuR_options <- function(...) {
  dots <- list(...)
  # No args: return current murmuR options
  if (!length(dots)) {
    return(list(
      ibm_pressurelevel = getOption("murmuR.ibm_pressurelevel"),
      months_seasons = getOption("murmuR.seasons"),
      bird_routes = getOption("murmuR.bird_cohorts")
    ))
  }
  # Allow passing a named list or named args
  if (length(dots) == 1L && is.list(dots[[1]]) && is.null(names(dots))) {
    dots <- dots[[1]]
  }
  if (is.null(names(dots)) || any(!nzchar(names(dots)))) {
    stop("All supplied options must be named.")
  }
  # Add prefix if missing
  full_names <- ifelse(
    startsWith(names(dots), "murmuR."),
    names(dots),
    paste0("murmuR.", names(dots))
  )
  names(dots) <- full_names
  do.call(options, dots)
}
