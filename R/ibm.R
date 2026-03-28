#' @keywords internal
#' @importFrom R6 R6Class
#' @importFrom geosphere destPoint
#' @importFrom sf st_bbox st_point st_as_sfc st_intersects st_set_crs
#' @importFrom stars st_get_dimension_values st_set_dimensions read_mdim
#' @importFrom suncalc getSunlightPosition
#' @importFrom units drop_units set_units
NULL

#' A migratory bird
#'
#' @export
Bird <- R6::R6Class(
  "Bird",
  public = list(
    #' @field id Bird identifier
    id = NA,
    #' @field lat Latitude of starting position
    lat = NA,
    #' @field lon Longitude of starting position
    lon = NA,
    #' @field env Environment in which bird is simulated
    env = NULL,
    #' @field start_day Day at which migration is initiated (relative to day 1
    #' of simulation) or a POSIXct datetime object
    start_day = NA,
    #' @field endogenous_heading Preferred migration direction (in degrees north)
    endogenous_heading = NA,
    #' @field pref_dir Preferred direction
    pref_dir = NA,
    #' @field pref_dir_std Standard deviation of preferred migration direction
    pref_dir_std = NA,
    #' @field airspeed Air speed in m/s
    airspeed = NA,
    #' @field groundspeed Ground speed in m/s
    groundspeed = NA,
    #' @field compensation Relative wind compensation (between 0 and 1)
    compensation = NA,
    #' @field energy Energy expenditure per unit travelled
    energy = NA,
    #' @field energy_tol Maximum energy expenditure (if <= 0, no headwinds tolerated)
    energy_tol = NA,
    #' @field departure_window Number of time steps after civil dusk within which
    #' the bird can take off
    departure_window = NA,
    #' @field target_pos Target coordinates (longitude, latitude)
    target_pos = c(NA, NA),
    #' @field pos Current coordinates (longitude, latitude)
    pos = c(NA, NA),
    #' @field state Migration state: 0 = Landed, 1 = Flying, -1 = Exited the
    #' simulation domain
    state = NA,
    #' @field tidx Time index
    tidx = NA,
    #' @field migrating Boolean indicating whether the bird is migrating
    migrating = NA,
    #' @field night_count Number of timesteps during the night
    night_count = NA,
    #' @field dir_north Flight direction (Degrees)
    dir_north = NA,
    #' @field heading Heading (radians)
    heading = NA,
    #' @field drift Drift relative to preferred migration direction (radians)
    drift = NA,

    #' @description
    #' Create a new Bird object
    #' @param id Identifier
    #' @param lat Starting latitude
    #' @param lon Starting longitude
    #' @param env Simulation environment
    #' @param start_day Day at which migration is initiated (relative to day 1 of
    #' simulation
    #' @param endogenous_heading Preferred migration direction (degrees)
    #' @param pref_dir_std Standard deviation of preferred migration direction
    #' @param airspeed Airspeed in m/s
    #' @param compensation Relative wind compensation (between 0 and 1)
    #' @param energy_tol Maximum energy expenditure (if <= 0, no headwinds
    #' are tolerated)
    #' @param departure_window Number of time steps after civil dusk within which
    #' birds can take off
    #' @param target_lat Target latitude
    #' @param target_lon Target longitude
    #' @return A new `Bird` object
    #'
    #' @note TODO: Confirm that endogenous and preferred direction are implemented
    #' correctly
    initialize = function(
      id,
      lat,
      lon,
      env,
      start_day,
      endogenous_heading = 215,
      pref_dir_std = 5,
      airspeed = 10,
      compensation = 0.5,
      energy_tol = 0,
      departure_window = 1,
      target_lat = NA,
      target_lon = NA
    ) {
      self$id <- id
      self$lat <- lat
      self$lon <- lon
      self$env <- env
      self$start_day <- start_day
      self$endogenous_heading <- endogenous_heading
      self$pref_dir <- self$endogenous_heading
      self$pref_dir_std <- pref_dir_std
      self$airspeed <- airspeed
      self$compensation <- compensation
      self$energy_tol <- energy_tol
      self$departure_window <- departure_window
      self$target_pos <- c(target_lon, target_lat)

      self$reset(lon, lat)
    },

    #' @description
    #' Reset Bird
    #' @param lon Initial longitude
    #' @param lat Initial latitude
    reset = function(lon, lat) {
      self$pos <- c(lon, lat)
      self$state <- 0 # 0 = Landed, 1 = Flying, -1 = Exited
      self$tidx <- 1
      self$migrating <- FALSE
      self$groundspeed <- 0
      self$night_count <- 0
      self$dir_north <- 0
    },

    #' @description
    #' Simulate bird movement for 1 time step
    step = function() {
      if (self$state == 1) {
        # Previously flying, so compute new position
        distance <- self$groundspeed * self$env$dt
        destpos <- geosphere::destPoint(self$pos, self$dir_north, distance)
        self$pos <- as.vector(destpos)
      }

      if (self$check_bounds()) {
        if (self$check_night()) {
          # Current conditions
          wind <- self$env$wind(
            self$tidx,
            self$pos[1],
            self$pos[2],
            self$pref_dir
          )
          self$adjust_heading(wind$speed, wind$dir)
          self$compute_drift(wind$speed, wind$dir)
          self$compute_groundspeed(wind$speed, wind$dir)

          # Check if weather conditions are supportive for migration
          self$compute_energy()
          fly <- self$check_departure(wind$speed, wind$dir)
          depart <- (self$night_count < self$departure_window) &
            self$state == 0 &
            fly
          keep_flying <- (self$state == 1) & fly

          if (depart | keep_flying) {
            self$state <- 1
            # Compute flight direction
            self$dir_north <- self$pref_dir + rad2deg(self$drift)
            self$dir_north <- (self$dir_north + 360) %% 360
          } else if ((self$state == 1) & !fly) {
            # Land because wind conditions are not suitable anymore
            self$state <- 0
            # Determine new preferred migration direction for next departure
            self$sample_pref_dir()
          }

          self$night_count <- self$night_count + 1
        } else {
          if (self$state == 1) {
            # Land because end of night has been reached
            self$state <- 0
            # Determine new preferred migration direction for next departure
            self$sample_pref_dir()
          }

          self$night_count <- 0
        }
      } else {
        # Left simulated region
        self$state <- -1
      }

      self$tidx <- self$tidx + 1

      invisible(self)
    },

    #' @description
    #' Check if bird is within simulation domain
    #' @return Boolean
    check_bounds = function() {
      as.vector(
        suppressMessages(
          suppressWarnings(
            sf::st_intersects(
              sf::st_as_sfc(self$env$bounds),
              sf::st_point(self$pos),
              sparse = FALSE
            )
          )
        )
      )
    },

    #' @description
    #' Check if time step falls between civil dusk and dawn
    #' @return Boolean
    check_night = function() {
      sun_start <- self$env$sun(self$tidx, self$pos[1], self$pos[2])
      if (self$tidx < length(self$env$time) - 1) {
        sun_end <- self$env$sun(self$tidx + 1, self$pos[1], self$pos[2])
      } else {
        return(FALSE)
      }
      night <- sun_start < -6 | sun_end < -6
      night
    },

    #' @description
    #' Determine actual migration direction by sampling around the preferred
    #' direction
    sample_pref_dir = function() {
      self$pref_dir <- rnorm(
        1,
        mean = self$compute_pref_dir(),
        sd = self$pref_dir_std
      )
    },

    #' @description
    #' Compute ideal migration direction based on the current and target location
    compute_pref_dir = function() {
      x <- self$target_pos[1] - self$pos[1]
      y <- self$target_pos[2] - self$pos[2]

      deg <- rad2deg(atan2(x, y))
      deg <- (deg + 180) %% 360 + 180
      deg
    },

    #' @description
    #' Compute birds' heading based on its wind compensation, air speed and wind
    #' conditions.
    #'
    #' If the desired compensation is not possible, choose the heading
    #' perpendicular to the preferred migration direction to compensate as much
    #' as possible.
    #'
    #' @param windspeed Windspeed in m/s
    #' @param winddir Wind direction in radians
    adjust_heading = function(windspeed, winddir) {
      self$heading <- -asin(
        clip(
          self$compensation * windspeed * sin(winddir) / self$airspeed,
          -1,
          1
        )
      )
    },

    #' @description
    #' Compute drift relative to the preferred migration direction
    #'
    #' @param windspeed Windspeed in m/s
    #' @param winddir Wind direction in radians
    compute_drift = function(windspeed, winddir) {
      self$drift <- atan(
        (self$airspeed * sin(self$heading) + windspeed * sin(winddir)) /
          (self$airspeed * cos(self$heading) + windspeed * cos(winddir))
      )
    },

    #' @description
    #' Compute ground speed resulting from air speed, heading, drift and wind
    #' conditions
    #'
    #' @param windspeed Windspeed in m/s
    #' @param winddir Wind direction in radians
    compute_groundspeed = function(windspeed, winddir) {
      self$groundspeed <- self$airspeed *
        cos(self$heading - self$drift) +
        windspeed * cos(winddir - self$drift)
    },

    #' @description
    #' Compute the energy expenditure per unit distance traveled along the
    #' preferred migration direction, relative to the optimal energy expenditure.
    #'
    #' For details, see McLaren et al. (2012) and Pennycuick (2008).
    compute_energy = function() {
      if (self$groundspeed <= 0) {
        # Bird is blown in opposite direction by wind
        self$energy <- Inf
      } else {
        self$energy <- self$airspeed / (self$groundspeed * cos(self$drift)) - 1
      }
    },

    #' @description
    #' Take decision on departure/landing
    #'
    #' The decision depends on when the bird initiates its migration, the required
    #' energy expenditure, and if the air speed is faster than the wind component
    #' perpendicular to the direction of travel.
    #'
    #' @param windspeed Windspeed in m/s
    #' @param winddir Wind direction in radians
    #'
    #' @return Boolean departure decision
    check_departure = function(windspeed, winddir) {
      if (!self$migrating) {
        dt <- difftime(
          self$env$time[self$tidx],
          self$env$time[1],
          units = "days"
        )
        if (inherits(self$start_day, "POSIXt")) {
          self$migrating <- self$start_day <= self$env$time[self$tidx]
        } else {
          self$migrating <- self$start_day <= dt
        }
      }

      check_speed <- self$airspeed >=
        self$compensation * windspeed * sin(winddir)
      check_energy <- self$energy <= self$energy_tol

      departure <- check_speed & check_energy & self$migrating
      departure
    },

    #' @description
    #' Print bird details
    #' @param all Print all bird properties if TRUE
    #' @note TODO: Implement printing of environment
    print = function(all = FALSE) {
      cat("Bird ", self$id, "\n", sep = "")
      cat(
        "Location: ",
        self$pos[2],
        ",",
        self$pos[1],
        " (latitude, longitude)\n",
        sep = ""
      )
      if (all) {
        cat(
          "Target location: ",
          self$target_pos[2],
          ",",
          self$target_pos[1],
          " (latitude, longitude)\n",
          sep = ""
        )
        cat("Startday: ", self$start_day, "\n", sep = "")
        cat("Endogenous heading: ", self$endogenous_heading, "\n", sep = "")
        cat("Preferred direction: ", self$pref_dir, "\n", sep = "")
        cat("Preferred direction std: ", self$pref_dir_std, "\n", sep = "")
        cat("Airspeed: ", self$airspeed, "\n", sep = "")
        cat("Compensation: ", self$compensation, "\n", sep = "")
        cat("Energy tolerance: ", self$energy_tol, "\n", sep = "")
        cat("Departure window: ", self$departure_window, "\n", sep = "")
        cat("\n")
      }
    }
  )
)

#' The bird migration simulation environment
#' @export
Environment <- R6::R6Class(
  "Environment",
  public = list(
    #' @field bounds Boundary of simulation environment
    bounds = NULL,
    #' @field windfield Windfield
    windfield = NULL,
    #' @field time Timestamps
    time = NULL,
    #' @field dt Timestep size
    dt = NULL,
    #' @field plid Pressure level ID
    plid = NULL,

    #' @description
    #' Create a new Environment object
    #' @param windfield Windfield as stars object from ERA5 with u and v
    #' components
    #' @param freq Timestep size in seconds
    #' @param pressurelevel Windfield pressure level in hPa
    #'
    #' @return A new `Environment` object
    initialize = function(windfield, freq = 3600, pressurelevel = 850) {
      self$bounds <- sf::st_bbox(windfield)
      self$windfield <- sf::st_set_crs(windfield, 4326)
      self$time <- stars::st_get_dimension_values(windfield, "time")
      self$dt <- abs(as.numeric(difftime(
        self$time[[2]],
        self$time[[1]],
        units = "secs"
      )))
      stopifnot(self$dt == freq)
      self$plid <- 1
    },

    #' @description
    #' Get wind speed and direction
    #' @param tidx Time index since start of simulation
    #' @param lon Longitude to extract from
    #' @param lat Latitude to extract from
    #' @param pref_dir Preferred migration direction (degrees)
    #'
    #' @return List with wind speed and direction relative to preferred migration
    #' direction `pref_dir`
    wind = function(tidx, lon, lat, pref_dir) {
      pt <- sf::st_point(c(lon, lat))
      pos <- sf::st_sfc(pt, crs = 4326)

      # @TODO: Below is a horrible workaround to extract wind at a given location
      # There must be a simpler way to do this, but the stars approach throws errors
      # wind_t <- stars::st_extract(self$windfield[c("u", "v"),,,tidx], pos)
      # wind_t <- stars::st_extract(self$windfield %>%
      #                               slice(time, tidx) %>%
      #                               slice(level, 7), pos)
      # wind_t_u <- raster::extract(
      #   suppressWarnings(as(self$windfield["u",,,7,tidx], "Raster")),
      #   sf::st_as_sf(pos)
      # )
      # wind_t_v <- raster::extract(
      #   suppressWarnings(as(self$windfield["v",,,7,tidx], "Raster")),
      #   sf::st_as_sf(pos)
      # )
      u <- units::drop_units(stars::st_extract(
        self$windfield["u", , , self$plid, tidx],
        pos
      ))$u
      v <- units::drop_units(stars::st_extract(
        self$windfield["v", , , self$plid, tidx],
        pos
      ))$v
      # u <- wind_t_u
      # v <- wind_t_v
      # u <- units::drop_units(wind_t$u)
      # v <- units::drop_units(wind_t$v)
      wind_speed <- sqrt(u^2 + v^2)
      wind_dir <- deg2rad(
        (uv2deg(u, v) -
          pref_dir +
          360) %%
          360
      )
      list("speed" = wind_speed, "dir" = wind_dir)
    },

    #' @description
    #' Get solar position
    #' @param tidx Time index since start of simulation
    #' @param lon Longitude to extract from
    #' @param lat Latitude to extract from
    #'
    #' @return Solar position in degrees
    sun = function(tidx, lon, lat) {
      time <- self$time[tidx]
      sun <- suncalc::getSunlightPosition(date = time, lat = lat, lon = lon)
      sundeg <- rad2deg(sun$altitude)
      sundeg
    }
  )
)

#' Container for collecting data on simulated birds
#' @export
DataCollection <- R6::R6Class(
  "DataCollection",
  public = list(
    #' @field time Timestamps for simulation
    time = NULL,
    #' @field timesteps Timesteps in simulations
    timesteps = NULL,
    #' @field num_birds Number of birds to simulate
    num_birds = NULL,
    #' @field settings List with settings
    settings = NULL,
    #' @field data Collection of simulation data
    data = list(),

    #' @description
    #' Create a new `DataCollection` object.
    #'
    #' The constructor sets up the number of birds, simulation time vector,
    #' timesteps, and settings, and prepares empty storage containers for
    #' simulation outputs.
    #'
    #' @param time A vector of timestamps for the simulation.
    #' @param num_birds Integer. Number of birds to simulate.
    #' @param settings A list of settings controlling the simulation.
    #'
    #' @return A new `DataCollection` object.
    initialize = function(time, num_birds, settings) {
      self$num_birds <- num_birds
      self$time <- time
      self$timesteps <- length(time)
      self$settings <- settings

      self$clear_data()
    },

    #' @description
    #' Reset the data storage containers for the simulation.
    #'
    #' This method initializes (or re-initializes) the `data` field with
    #' empty arrays for storing bird trajectories, states, groundspeeds,
    #' and flight directions.
    clear_data = function() {
      self$data <- list(
        "trajectories" = array(
          data = NA,
          dim = c(self$timesteps, self$num_birds, 2)
        ),
        "states" = array(data = NA, dim = c(self$timesteps, self$num_birds)),
        "groundspeeds" = array(
          data = NA,
          dim = c(self$timesteps, self$num_birds)
        ),
        "directions" = array(
          data = NA,
          dim = c(self$timesteps, self$num_birds)
        ),
        "time" = array(data = NA, dim = self$timesteps)
      )
    },

    #' @description
    #' Collect data for all given birds at current time step
    #' @param tidx Time index
    #' @param birds List of Birds objects
    collect = function(tidx, birds) {
      for (bird in birds) {
        self$data$trajectories[tidx, bird$id, ] <- c(bird$pos[1], bird$pos[2])
        self$data$states[tidx, bird$id] <- bird$state
        self$data$groundspeeds[tidx, bird$id] <- bird$groundspeed
        self$data$directions[tidx, bird$id] <- bird$dir_north
        self$data$time[tidx] <- self$time[tidx]
      }
    },

    #' @description
    #' Save the collected data to a given location
    #' @param filepath File path to save results to as RDS file
    #' @param all_outputs If TRUE, save groundspeeds and directions as well
    save = function(filepath, all_outputs = FALSE) {
      data <- self$data
      data$settings <- self$settings
      if (!all_outputs) {
        data[c("groundspeeds", "directions")] <- NULL
      }
      saveRDS(data, file = filepath)
    }
  )
)

#' Simulation of multiple birds migrating within a given environment
#' TODO Implement spawn locations w/ line and source areas
#' @export
Simulation <- R6::R6Class(
  "Simulation",
  public = list(
    #' @field settings List of simulation settings
    settings = NULL,
    #' @field env Environment object
    env = NULL,
    #' @field birds Bird objects contained within simulation
    birds = NULL,
    #' @field data DataCollection object with simulation outputs
    data = NULL,

    #' @description
    #' Initialize simulation
    #' @param env Environment object storing wind fields
    #' @param settings List of simulation settings
    initialize = function(env, settings) {
      self$env <- env
      self$settings <- settings
      if (!is.null(self$settings$rngseed)) {
        set.seed(self$settings$rngseed)
      }

      self$spawn_birds()
      self$data <- DataCollection$new(
        self$env$time,
        length(self$birds),
        settings
      )
      invisible(self)
    },

    #' @description
    #' Spawn birds to simulate
    spawn_birds = function() {
      self$birds <- list()
      for (i in 1:self$settings$num_birds) {
        # Sample spawn location
        sample_bbox <- sf::st_bbox(self$env$bounds)
        if (self$settings$season == "autumn") {
          if (runif(1) > 0.5) {
            lat <- sample_bbox$ymax
            lat <- lat - runif(1, min = 0, max = 10)
            lon <- runif(1, min = sample_bbox$xmin, max = sample_bbox$xmax)
            lon <- lon - runif(1, min = 0, max = 15)
          } else {
            lat <- runif(1, min = sample_bbox$ymin, max = sample_bbox$ymax)
            lat <- lat - runif(1, min = 0, max = 10)
            lon <- sample_bbox$xmax
            lon <- lon - runif(1, min = 0, max = 15)
          }
        } else if (self$settings$season == "spring") {
          if (runif(1) > 0.5) {
            lat <- sample_bbox$ymin
            lat <- lat + runif(1, min = 0, max = 10)
            lon <- runif(1, min = sample_bbox$xmin, max = sample_bbox$xmax)
            lon <- lon + runif(1, min = 0, max = 15)
          } else {
            lat <- runif(1, min = sample_bbox$ymin, max = sample_bbox$ymax)
            lat <- lat + runif(1, min = 0, max = 10)
            lon <- sample_bbox$xmin
            lon <- lon + runif(1, min = 0, max = 15)
          }
        }

        # Sample start day
        # TODO Implement settings-based start dates
        start_day <- sample(self$env$time, 1)
        energy_tol <- rnorm(1, mean = 0.5, sd = 0.25)

        self$birds[[i]] <- Bird$new(
          i,
          lat = lat,
          lon = lon,
          env = self$env,
          target_lat = self$settings$targetpos["lat"],
          target_lon = self$settings$targetpos["lon"],
          start_day = start_day,
          energy_tol = energy_tol,
          endogenous_heading = self$settings$endogenousheading,
          pref_dir_std = self$settings$prefdirstd
        )
      }
    },

    #' @description
    #' Run simulations
    #' @param steps Integer. Number of steps to run the simulation for
    run = function(steps = NULL) {
      if (is.null(steps)) {
        steps <- 1:length(self$env$time)
      }

      for (step in steps) {
        for (bird in self$birds) {
          bird$step()

          if (bird$state == 1 && self$settings$verbose) {
            self$print_bird(bird, step)
          }
        }
        self$data$collect(step, self$birds)
      }
      invisible(self)
    },

    #' @description
    #' Save simulation outputs to file
    #' @param filepath String. Filepath to RDS file to save outputs in.
    #' @param all_outputs Boolean. If TRUE, include groundspeeds and directions
    save = function(filepath, all_outputs = FALSE) {
      self$data$save(filepath, all_outputs)
      invisible(self)
    },

    #' @description
    #' Print information about a Bird object
    #' @param bird Bird object
    #' @param step Integer. Step number.
    print_bird = function(bird, step) {
      b <- as.list(bird)
      cat(paste0("Bird: ", b$id, "\n"))
      cat(paste0("Timestep: ", self$env$time[[step]], " (", step, ")\n"))
      ignore <- mapply(
        function(x, name) {
          if (
            typeof(x)[[1]] %in% c("double", "logical", "integer", "POSIXct")
          ) {
            cat(paste0(name, " (", class(x), "): ", x, "\n"))
          }
        },
        b,
        names(b),
        SIMPLIFY = FALSE
      )
      cat(paste0("============================================\n"))
    }
  )
)

#' Run individual-based model simulations
#'
#' Simulate the movement of cohorts of migratory birds using ERA5
#' pressure-level wind fields as input. The function sets up an
#' environment, spawns the specified number of individuals, and
#' runs repeated simulations (replicates). Results are returned as
#' a tidy `data.table` suitable for further analysis.
#'
#' @param era5_files Character vector of file paths to ERA5
#'   pressure-level NetCDF files.
#' @param cohort A named list describing the simulated cohort. Must
#'   include `name`, `season`, `endogenous_heading`, `target_lat`,
#'   and `target_lon`.
#' @param nbirds Number of individuals per simulation replicate.
#' @param nsims Number of simulation replicates. Defaults to 1.
#' @param pressurelevel Numeric; ERA5 pressure level in hPa (default is 850).
#' @param randomseed Optional integer random seed. If `NULL` (the default),
#'   no seed is set.
#' @param timesteps Optional integer vector. If supplied, clips the time
#'   dimension of the wind fields to these indices.
#' @param prefdirstd Numeric; standard deviation (degrees) around the
#'   preferred migration direction. Defaults to 5.
#' @param verbose Logical; if `TRUE`, print progress messages from the
#'   simulation engine. Defaults to `FALSE`.
#' @param ... Additional options passed to [bind_tracks()], e.g.
#'   `groundspeeds = TRUE` or `directions = TRUE` to retain these
#'   variables in the output.
#'
#' @return A `data.table` with one row per bird per timestep. Columns include:
#'   - `tidx`: time index
#'   - `bird`: bird ID
#'   - `x`, `y`: longitude and latitude
#'   - `state`: bird state (0 = grounded, 1 = flying, -1 = left simulation area)
#'   - `sim_id`: simulation replicate ID
#'   Additional columns may be included if requested via `...`.
#'
#' @details
#' Parallel execution is handled entirely by the **future** ecosystem.
#' By default, simulations run sequentially (`future::plan("sequential")`).
#' To enable parallelism, call [future::plan()] before `run_ibm()`, e.g.:
#'
#' ```
#' future::plan("multisession", workers = future::availableCores() - 1)
#' out <- run_ibm(era5_files, cohort, nbirds = 100, nsims = 10)
#' ```
#'
#' Workers launched in parallel can only access installed packages.
#' If you are developing `murmuR` with `devtools::load_all()`, run in
#' sequential mode or install the package locally before switching to
#' parallel execution.
#'
#' @section Example:
#' ```
#' files <- list.files("path/to/era5", pattern = "*.nc", full.names = TRUE)
#' cohort <- list(
#'   name = "sw",
#'   season = "autumn",
#'   endogenous_heading = 215,
#'   target_lat = 36,
#'   target_lon = -5
#' )
#'
#' # run 2 birds across 3 replicates for 2 days
#' run_ibm(files, cohort, nbirds = 2, nsims = 3, timesteps = 1:48)
#' ```
#'
#' @export
run_ibm <- function(
  era5_files,
  cohort,
  nbirds,
  nsims = 1,
  pressurelevel = 850,
  randomseed = NULL,
  timesteps = NULL,
  prefdirstd = 5,
  verbose = FALSE,
  ...
) {
  start_time <- Sys.time()
  sf::sf_use_s2(FALSE)

  assertthat::assert_that(
    assertthat::has_name(cohort, "endogenous_heading"),
    assertthat::has_name(cohort, "target_lat"),
    assertthat::has_name(cohort, "target_lon"),
    assertthat::has_name(cohort, "season"),
    assertthat::has_name(cohort, "name")
  )

  if (inherits(future::plan(), "sequential")) {
    message(
      "Note: running sequentially. Use future::plan(multisession) or similar to enable parallelism."
    )
  }

  if (!inherits(future::plan(), "sequential")) {
    if (!dirname(system.file(package = "murmuR")) %in% .libPaths()) {
      stop(
        "Parallel execution requires 'murmuR' to be installed. ",
        "Please install package before retrying."
      )
    }
  }

  # Read year and pressure level id
  read_year_plid <- function(path, pressurelevel) {
    nc <- ncdf4::nc_open(path)
    on.exit(ncdf4::nc_close(nc))

    time_name <- nc$dim[grep("time", names(nc$dim))][[1]]$name
    year <- as.numeric(format(as.POSIXct(nc$dim[[time_name]]$vals)[[1]], "%Y"))
    pl_name <- nc$dim[grep("level", names(nc$dim))][[1]]$name
    plid <- which(ncdf4::ncvar_get(nc, varid = pl_name) == pressurelevel)
    return(list(year = year, plid = plid))
  }

  year_plid <- read_year_plid(era5_files[[1]], pressurelevel)
  year <- year_plid$year
  cohort$year <- year

  settings <- list(
    num_birds = nbirds,
    rngseed = randomseed,
    season = cohort[["season"]],
    cohort = cohort,
    endogenousheading = cohort[["endogenous_heading"]],
    prefdirstd = prefdirstd,
    pressurelevel = pressurelevel,
    targetpos = c(
      "lon" = cohort[["target_lon"]],
      "lat" = cohort[["target_lat"]]
    ),
    verbose = verbose
  )

  read_winds <- function(x) {
    nc <- ncdf4::nc_open(x)
    if (!all(c("u", "v") %in% names(nc$var))) {
      warning(glue::glue(
        "Skipping simulation with file {x}: u and v winds not present"
      ))
      ncdf4::nc_close(nc)
      return(NULL)
    }
    # Read time metadata now; read_mdim may return numeric indices instead of
    # POSIXct for the time/valid_time dimension when using offset/count.
    timenames <- c("time", "valid_time")
    timename  <- timenames[timenames %in% names(nc$dim)][[1L]]
    timevals  <- nc$dim[[timename]]$vals
    timeunits <- nc$dim[[timename]]$units
    ncdf4::nc_close(nc)

    w <- stars::read_mdim(
      x,
      variable = c("u", "v"),
      offset = c(0, 0, year_plid$plid, 0),
      count = c(NA, NA, 1, NA)
    )

    # If read_mdim returned numeric indices, replace with decoded POSIXct.
    time_dim <- timenames[timenames %in% names(dim(w))]
    if (length(time_dim) > 0L) {
      tv <- stars::st_get_dimension_values(w, time_dim[[1L]])
      if (!inherits(tv, "POSIXct")) {
        posix_times <- as.POSIXct(
          units::as_units(timevals, timeunits),
          tz = "UTC"
        )
        w <- stars::st_set_dimensions(w, which = time_dim[[1L]], values = posix_times)
      }
    }

    w
  }

  winds <- purrr::compact(lapply(era5_files, read_winds))

  # Gather corrected POSIXct times from individual files before combining.
  # stars::c(..., along = 4) strips POSIXct from the merged time dimension,
  # so we must reapply the values after the merge.
  wind_timenames <- c("time", "valid_time")
  wind_times <- purrr::compact(lapply(winds, function(w) {
    td <- wind_timenames[wind_timenames %in% names(dim(w))]
    if (length(td)) stars::st_get_dimension_values(w, td[[1L]]) else NULL
  }))

  wind <- do.call("c", c(winds, list(along = 4))) |> sf::st_set_crs(4326)
  rm(winds)
  gc()

  # Standardize time dimension name
  if ("valid_time" %in% names(dim(wind))) {
    wind <- stars::st_set_dimensions(wind, which = "valid_time", names = "time")
  }

  # Restore POSIXct time values that c() may have stripped
  if (length(wind_times) > 0L) {
    tc <- stars::st_get_dimension_values(wind, "time")
    if (!inherits(tc, "POSIXct")) {
      all_times <- do.call(c, wind_times)
      wind <- stars::st_set_dimensions(wind, which = "time", values = all_times)
    }
  }

  if (!is.null(timesteps)) {
    wind <- wind[,,,, timesteps]
  }

  runner <- function(x, settings, wind, pressurelevel) {
    if (!is.null(settings$rngseed)) {
      settings$rngseed <- settings$rngseed + x
    }

    env <- Environment$new(wind, pressurelevel = pressurelevel)
    sim <- Simulation$new(env, settings)
    sim$run()

    return(sim)
  }

  msg_start <- glue::glue(
    "Starting {nsims} simulations with a total of {nbirds * nsims} simulated \\
    migrants at {Sys.time()}"
  )
  message(msg_start)

  progressr::with_progress({
    p <- progressr::progressor(along = seq_len(nsims))

    results <- future.apply::future_lapply(
      seq_len(nsims),
      function(x, ...) {
        res <- runner(x, ...)
        p()
        res
      },
      settings = settings,
      wind = wind,
      pressurelevel = pressurelevel,
      future.seed = TRUE
    )
  })

  end_time <- Sys.time()
  time_taken <- hms(as.numeric(difftime(end_time, start_time, units = 'secs')))

  msg_end <- glue::glue(
    "Finished {nsims} simulations with a total of {nbirds * nsims} simulated \\
    migrants at {Sys.time()}
    Time elapsed: {time_taken}"
  )
  message(msg_end)

  track_list <- lapply(results, function(sim) sim$data$data)
  results <- bind_tracks(track_list, ...)

  return(results)
}


#' Convert u, v components to degrees
#'
#' @param u U component
#' @param v V component
#'
#' @return Degrees
#'
uv2deg <- function(u, v) {
  ((180 * atan2(u, v) / pi) + 360) %% 360
}

#' Convert degrees and speed to u, v components
#'
#' @param deg Degrees
#' @param speed Speed
#'
#' @return List with u and v components
#'
deg2uv <- function(deg, speed) {
  u <- speed * sin(deg2rad(deg))
  v <- speed * cos(deg2rad(deg))
  list("u" = u, "v" = v)
}

#' Convert radians to degrees
#'
#' @param r Radians
#'
#' @return Degrees
#'
rad2deg <- function(r) {
  r * (180 / pi)
}

#' Convert degrees to radians
#'
#' @param d Degrees
#'
#' @return Radians
#'
deg2rad <- function(d) {
  d * (pi / 180)
}

#' Clip values to a certain range
#'
#' @param x Values
#' @param lower Lowest bound of range
#' @param upper Highest bound of range
#'
#' @return Values clipped to range between `lower` and `upper`
#'
clip <- function(x, lower, upper) {
  pmax(pmin(x, upper), lower)
}
