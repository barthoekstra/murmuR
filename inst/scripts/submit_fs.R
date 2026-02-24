#!/usr/bin/env Rscript
# Submit feature selection jobs to Slurm via batchtools
library(murmuR)
library(batchtools)
library(data.table)

reg_dir <- "fs/batchtools_registry"
if (!dir.exists(reg_dir)) {
  reg <- makeExperimentRegistry(
    file.dir = reg_dir,
    packages = c("murmuR", "mlr3", "mlr3tuning", "mlr3learners",
                 "mlr3extralearners", "mlr3fselect", "mlr3pipelines",
                 "lightgbm", "duckdb")
  )
} else {
  reg <- loadRegistry(reg_dir, writeable = TRUE)
}

tmpl <- system.file("templates/slurm/fs.tmpl", package = "murmuR")
reg$cluster.functions <- makeClusterFunctionsSlurm(template = tmpl)

radars        <- c("nlhrw", "nldhl")
seasons       <- c("autumn", "spring")
env_samplings <- c("dynamic", "static_stopover_enroute", "static_stopover", "radar")
learner_type  <- "tweedie"

addAlgorithm("fs", fun = function(job, data, instance, radar, season, learner, sampling, ...) {
  library(murmuR)
  do_fs(learner = learner, radar = radar, season = season, sampling = sampling, test = FALSE)
})

learners_all <- make_learners()
# Only regular (non-target-transformed) Tweedie
learner_list <- learners_all[[learner_type]][1]

design <- data.table::rbindlist(lapply(learner_list, function(lrn) {
  data.table::CJ(
    radar    = radars,
    season   = seasons,
    sampling = env_samplings,
    learner  = list(lrn),
    sorted   = FALSE
  )
}))

addProblem("dummy", fun = function(...) list())
addExperiments(
  prob.designs = list(dummy = data.table(dummy = NA)),
  algo.designs = list(fs = design)
)

submitJobs(resources = list(template = tmpl))
