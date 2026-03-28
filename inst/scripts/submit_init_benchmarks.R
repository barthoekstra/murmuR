#!/usr/bin/env Rscript
# Submit initial model benchmark jobs to Slurm via batchtools
library(murmuR)
library(batchtools)
library(data.table)

reg_dir <- "init_model_benchmark/batchtools_registry"
if (!dir.exists(reg_dir)) {
  reg <- makeExperimentRegistry(
    file.dir = reg_dir,
    packages = c("murmuR", "mlr3", "mlr3verse", "mlr3learners",
                 "mlr3extralearners", "mlr3pipelines", "lightgbm",
                 "duckdb", "rlang")
  )
} else {
  reg <- loadRegistry(reg_dir, writeable = TRUE)
}

tmpl <- system.file("templates/slurm/init_benchmarks.tmpl", package = "murmuR")
reg$cluster.functions <- makeClusterFunctionsSlurm(template = tmpl)

radars        <- c("nlhrw", "nldhl")
seasons       <- c("autumn", "spring")
env_samplings <- c("dynamic", "static_stopover_enroute", "static_stopover", "radar")

all_learners <- unlist(make_learners(), recursive = FALSE)

addAlgorithm("benchmark", fun = function(job, data, instance,
                                         radar, season, learner, sampling, ...) {
  library(murmuR)
  do_init_model_benchmark(radar = radar, season = season,
                           sampling = sampling, learner = learner)
})

design <- data.table::rbindlist(lapply(all_learners, function(lrn) {
  data.table::CJ(
    radar    = radars,
    season   = seasons,
    sampling = env_samplings,
    learner  = list(lrn),
    sorted   = FALSE
  )
}))

message(nrow(design), " benchmark jobs to submit")

addProblem("dummy", fun = function(...) list())
addExperiments(
  prob.designs = list(dummy = data.table(dummy = NA)),
  algo.designs = list(benchmark = design)
)

submitJobs(resources = list(template = tmpl))
