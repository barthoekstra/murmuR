#' @keywords internal
#' @import data.table
#' @import ncmeta
NULL

utils::globalVariables(".")

.onLoad <- function(libname, pkgname) {
  options(murmuR.data_path = getOption("murmuR.data_path", default = "data/"))
}

#' Construct a path relative to the murmuR data directory
#'
#' Returns a file path by joining the `murmuR.data_path` option with the
#' supplied path components. The data path can be configured via
#' `options(murmuR.data_path = "/path/to/data")`.
#'
#' @param ... Path components passed to [file.path()].
#'
#' @return A character string with the full path.
#' @keywords internal
murmuR_path <- function(...) file.path(getOption("murmuR.data_path"), ...)
