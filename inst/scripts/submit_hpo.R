#!/usr/bin/env Rscript
# Submit HPO jobs to Slurm via batchtools
# Run from the project root (where data/ lives)
library(murmuR)
library(batchtools)
library(data.table)

reg_dir <- "hpo/batchtools_registry"
if (!dir.exists(reg_dir)) {
  reg <- makeExperimentRegistry(
    file.dir = reg_dir,
    packages = c("murmuR", "mlr3", "mlr3tuning", "mlr3learners",
                 "mlr3fselect", "lightgbm", "duckdb")
  )
} else {
  reg <- loadRegistry(reg_dir, writeable = TRUE)
}

tmpl <- system.file("templates/slurm/hpo.tmpl", package = "murmuR")
reg$cluster.functions <- makeClusterFunctionsSlurm(template = tmpl)

radars        <- c("nlhrw", "nldhl")
seasons       <- c("autumn", "spring")
env_samplings <- c("dynamic", "static_stopover_enroute", "static_stopover", "radar")
reps          <- 1:10

addAlgorithm("hpo", fun = function(job, data, instance, radar, season, sampling, rep, ...) {
  library(murmuR)
  do_hpo(radar, season, sampling, test = FALSE, rep = rep)
})

design <- CJ(radar = radars, season = seasons, sampling = env_samplings, rep = reps)

addProblem("dummy", fun = function(...) list())
addExperiments(
  prob.designs = list(dummy = data.table(dummy = NA)),
  algo.designs = list(hpo = design)
)

submitJobs(resources = list(template = tmpl))
