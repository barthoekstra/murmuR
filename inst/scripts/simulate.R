#!/usr/bin/env Rscript
# IBM simulation worker script
# Usage: Rscript simulate.R [options]
# See --help for available options.

library(murmuR)
library(optparse)
library(parallel)

parser <- OptionParser()
parser <- add_option(parser, c("-d", "--datadir"), type = "character",
                     help = "ERA5 pressure-level data directory (with trailing /)",
                     default = NULL)
parser <- add_option(parser, c("-t", "--targetdir"), type = "character",
                     help = "Output directory for tracks (with trailing /)",
                     default = NULL)
parser <- add_option(parser, c("-y", "--year"), type = "integer",
                     help = "Simulation year", default = 2017L)
parser <- add_option(parser, c("-s", "--season"), type = "character",
                     help = "Season: autumn or spring", default = "autumn")
parser <- add_option(parser, c("-n", "--nbirds"), type = "integer",
                     help = "Birds per simulation", default = 100L)
parser <- add_option(parser, c("-N", "--nsims"), type = "integer",
                     help = "Number of simulations (default: cores - 1)",
                     default = detectCores() - 1L)
parser <- add_option(parser, c("-r", "--randomseed"), type = "integer",
                     help = "RNG seed")
parser <- add_option(parser, c("-T", "--timesteps"), type = "integer",
                     help = "Limit timesteps from dataset start")
parser <- add_option(parser, c("-j", "--jobid"), type = "integer",
                     help = "Job ID for unique filenames", default = 1L)
parser <- add_option(parser, c("-c", "--cores"), type = "integer",
                     help = "CPU cores to use", default = detectCores() - 1L)
parser <- add_option(parser, c("-e", "--endogenousheading"), type = "integer",
                     help = "Endogenous migration heading (degrees)", default = 215L)
parser <- add_option(parser, c("-p", "--prefdirstd"), type = "integer",
                     help = "Preferred direction std", default = 5L)
parser <- add_option(parser, c("-R", "--pressurelevel"), type = "integer",
                     help = "Flight pressure level (hPa)", default = ibm_pressurelevel)
parser <- add_option(parser, c("-o", "--cohort"), type = "character",
                     help = "Cohort name (overrides heading/target if set)",
                     default = "cohort1")
parser <- add_option(parser, c("-l", "--targetpos"), type = "character",
                     help = "Target position as lat,lon", default = NA)
parser <- add_option(parser, c("-x", "--testmode"), action = "store_true",
                     default = FALSE, help = "Run in test mode (sequential)")
args <- parse_args(parser)

start_time <- Sys.time()
message("Start time: ", start_time)

sf::sf_use_s2(FALSE)

datadir   <- args$datadir   %||% murmuR_path("ecmwf-era5-pressurelevels/")
targetdir <- args$targetdir %||% murmuR_path("tracks/")
dir.create(targetdir, recursive = TRUE, showWarnings = FALSE)

if (!is.na(args$cohort)) {
  cohort_info        <- bird_routes[[args$season]][[args$cohort]]
  args$endogenousheading <- cohort_info$endogenous_heading
  targetpos          <- c(lat = cohort_info$target_pos$target_lat,
                          lon = cohort_info$target_pos$target_lon)
}

if (is.na(args$targetpos)) {
  targetpos <- c(
    lat = bird_routes[[args$season]][[args$cohort]]$target_pos$target_lat,
    lon = bird_routes[[args$season]][[args$cohort]]$target_pos$target_lon
  )
} else if (is.character(args$targetpos)) {
  tp        <- as.numeric(strsplit(args$targetpos, ",")[[1]])
  targetpos <- c(lat = tp[[1]], lon = tp[[2]])
}

ecmwf_files <- file.path(
  datadir, args$year,
  paste0(args$year, sprintf("%02d", months_seasons[[args$season]]), ".nc")
)
message("ERA5 files: ", paste(ecmwf_files, collapse = ", "))

wind <- stars::read_mdim(ecmwf_files[[1]], variable = "u")
tryCatch(
  plid <- which(units::drop_units(stars::st_get_dimension_values(wind, "level"))
                == args$pressurelevel),
  error = function(e) {
    plid <<- which(units::drop_units(stars::st_get_dimension_values(wind, "pressure_level"))
                   == args$pressurelevel)
    message("Used 'pressure_level' dimension")
  }
)

winds <- lapply(ecmwf_files, function(f) {
  stars::read_mdim(f, variable = c("u", "v"),
                   offset = c(0, 0, plid - 1L, 0), count = c(NA, NA, 1L, NA))
})
wind <- do.call("c", c(winds, list(along = 4))) |> sf::st_set_crs(4326)

if ("valid_time" %in% names(dim(wind))) {
  wind <- stars::st_set_dimensions(wind, "valid_time", names = "time")
}
rm(winds); gc()

if (!is.null(args$timesteps)) wind <- wind[, , , , seq_len(args$timesteps)]

env <- Environment$new(wind, pressurelevel = args$pressurelevel)

settings <- list(
  num_birds          = args$nbirds,
  rngseed            = args$randomseed,
  season             = args$season,
  cohort             = args$cohort,
  endogenousheading  = args$endogenousheading,
  prefdirstd         = args$prefdirstd,
  pressurelevel      = args$pressurelevel,
  targetpos          = targetpos,
  testmode           = args$testmode
)

year_dir <- file.path(targetdir, args$year)
dir.create(year_dir, recursive = TRUE, showWarnings = FALSE)

sim_fn <- function(x) {
  message(sprintf("Simulation %d of %d started at %s", x, args$nsims, Sys.time()))
  out <- file.path(year_dir, sprintf("%d_%s_%d_%d_%d.RDS",
                                     args$year, args$season, args$jobid, x,
                                     args$endogenousheading))
  Simulation$new(env, settings)$run()$save(out)
  message(sprintf("Simulation %d finished at %s", x, Sys.time()))
}

if (args$testmode) {
  lapply(seq_len(args$nsims), sim_fn)
} else {
  mclapply(seq_len(args$nsims), sim_fn, mc.cores = args$cores)
}

end_time <- Sys.time()
message("Time elapsed: ", hms(as.numeric(difftime(end_time, start_time, units = "secs"))))
message("End time: ", end_time)
