#' @keywords internal
#' @import data.table
#' @import ncmeta
#' @importFrom stats cor sd
#' @importFrom lightgbm lgb.importance
#' @importFrom mlr3extralearners LearnerRegrGBM
#' @importFrom mlr3mbo bayesopt_ego
NULL

utils::globalVariables(c(

  ".", "..keep", "..keep_cols",

 # tracks / IBM
 "bird", "tidx", "tidx_orig", "tidx_departure", "state", "x", "y",
 "geometry", "radar", "in_target", "wedge", "flight_id", "flight_in_target",
 "period_id", "num_periods", "min_tidx", "last_state0_tidx", "migration",

 # annotation / phenology
 "datetime", "is_day", "solar_elev", "solar_azim", "solar_elevation_change",
 "transition", "group_id", "day_num", "night_num", "day_night",

 # ECMWF
 "time", "level",

 # radar / VPTS
 "height", "interpolated", "i.interpolated", "dens", "mtr", "mt", "vid",
 "rdr_opt_alt", "rdr_theta", "rdr_u", "rdr_v", "rdr_wa_distance_to_opt",
 "rdr_wind_assist", "rdr_wind_dir", "rdr_wind_speed", "rdr_wind_to",

 # model data / measures
 "response", "truth", "period_number", "period_vid", "period_mtr",
 "period_rank_vid", "period_rank_mtr", "prop_mt", "prop_mtr", "prop_vid",
 "season_mt", "vid_pred", "vid_truth", "vid_pred_rank", "vid_truth_rank",
 "vid_sum_pred", "vid_sum_truth", "nr_identified",

 # stopover / LSM
 "stp_lsm",

 # mlr3
 "regr.rmse"
))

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
