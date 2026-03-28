# Update CRAN packages that murmuR depends on, in parallel.
# - Skips duckdb
# - Skips packages already at their CRAN version
# - Uses multiple CPUs via Ncpus

pkgs_all <- c(
  # Imports
  "assertthat", "bioRad", "batchtools", "data.table", "dplyr", "DBI",
  "future", "future.apply", "geosphere", "ggplot2", "glue", "lightgbm",
  "lubridate", "mlr3", "mlr3db", "mlr3extralearners", "mlr3fselect",
  "mlr3mbo", "mlr3pipelines", "mlr3tuning", "mlr3verse", "nanoparquet",
  "ncdf4", "ncmeta", "progressr", "purrr", "R6", "rlang", "sf", "stars",
  "stringr", "suncalc", "tictoc", "units",
  # Suggests
  "optparse", "testthat"
)

# Identify which are available on CRAN
cran_available <- available.packages(repos = "https://cloud.r-project.org")
pkgs_cran <- pkgs_all[pkgs_all %in% rownames(cran_available)]
pkgs_not_cran <- pkgs_all[!pkgs_all %in% rownames(cran_available)]

if (length(pkgs_not_cran) > 0) {
  message("Skipping (not on CRAN): ", paste(pkgs_not_cran, collapse = ", "))
}

# Find which CRAN packages are outdated
installed <- as.data.frame(installed.packages()[, c("Package", "Version")])
needs_update <- vapply(pkgs_cran, function(pkg) {
  if (!pkg %in% installed$Package) return(TRUE)  # not installed → install it
  installed_ver <- installed$Version[installed$Package == pkg]
  cran_ver      <- cran_available[pkg, "Version"]
  package_version(installed_ver) < package_version(cran_ver)
}, logical(1))

to_update <- pkgs_cran[needs_update]
up_to_date <- pkgs_cran[!needs_update]

message("Already up-to-date (", length(up_to_date), "): ",
        paste(up_to_date, collapse = ", "))

if (length(to_update) == 0) {
  message("Nothing to update.")
} else {
  message("Updating (", length(to_update), "): ",
          paste(to_update, collapse = ", "))
  ncpus <- max(1L, parallel::detectCores() - 1L)
  message("Using ", ncpus, " CPUs")
  install.packages(
    to_update,
    repos  = "https://cloud.r-project.org",
    Ncpus  = ncpus,
    dependencies = FALSE  # only update the listed packages themselves
  )
}
