#' @keywords internal
#' @import data.table
#' @import ncmeta
NULL

utils::globalVariables(".")

.onLoad <- function(libname, pkgname) {
  options(auguR.data_path = getOption("auguR.data_path", default = "data/"))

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

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    "auguR -- reading the flight of birds to forecast the future\n",
    "    In ancient Rome, augures were priests who interpreted the\n",
    "    will of the gods by studying the flight patterns of birds.\n",
    "    This package follows in that tradition: simulating bird\n",
    "    flight to forecast bird migration."
  )
}

#' Construct a path relative to the auguR data directory
#'
#' Returns a file path by joining the `auguR.data_path` option with the
#' supplied path components. The data path can be configured via
#' `options(auguR.data_path = "/path/to/data")`.
#'
#' @param ... Path components passed to [file.path()].
#'
#' @return A character string with the full path.
#' @export
auguR_path <- function(...) file.path(getOption("auguR.data_path"), ...)
