#' @keywords internal
#' @import data.table
#' @import ncmeta
NULL

utils::globalVariables(".")

.onLoad <- function(libname, pkgname) {
  options(murmuR.data_path = getOption("murmuR.data_path", default = "data/"))

  mlr3::mlr_measures$add("regr.peaknights",           MeasureRegrPeakNightsIdentified)
  mlr3::mlr_measures$add("regr.peaknightslowalt",      MeasureRegrPeakNightsIdentifiedLowAltitude)
  mlr3::mlr_measures$add("regr.propmig",               MeasureRegrMigrationProportion)
  mlr3::mlr_measures$add("regr.propmiglowalt",         MeasureRegrMigrationProportionLowAltitude)
  mlr3::mlr_measures$add("regr.propmigrtt",            MeasureRegrMigrationProportionRelToTruth)
  mlr3::mlr_measures$add("regr.propmiglowaltrtt",      MeasureRegrMigrationProportionLowAltitudeRelToTruth)
  mlr3::mlr_measures$add("regr.peakhours",             MeasureRegrPeakHoursIdentified)
  mlr3::mlr_measures$add("regr.peakhourslowalt",       MeasureRegrPeakHoursIdentifiedLowAltitude)
  mlr3::mlr_measures$add("regr.nightsneeded",          MeasureRegrMigrationNightsNeeded)
  mlr3::mlr_measures$add("regr.nightsneededlowalt",    MeasureRegrMigrationNightsNeededLowAlt)
  mlr3::mlr_measures$add("regr.nightsneededrtt",       MeasureRegrMigrationNightsNeededRelToTruth)
  mlr3::mlr_measures$add("regr.nightsneededlowaltrtt", MeasureRegrMigrationNightsNeededLowAltRelToTruth)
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
#' @export
murmuR_path <- function(...) file.path(getOption("murmuR.data_path"), ...)
