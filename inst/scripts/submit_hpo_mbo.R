#!/usr/bin/env Rscript
# Submit MBO HPO jobs to Slurm via batchtools
library(murmuR)
library(batchtools)
library(data.table)

reg_dir <- "hpo_mbo/batchtools_registry"
if (!dir.exists(reg_dir)) {
  reg <- makeExperimentRegistry(
    file.dir = reg_dir,
    packages = c("murmuR", "mlr3", "mlr3tuning", "mlr3learners",
                 "mlr3mbo", "lightgbm", "duckdb")
  )
} else {
  reg <- loadRegistry(reg_dir, writeable = TRUE)
}

tmpl <- system.file("templates/slurm/hpo_mbo.tmpl", package = "murmuR")
reg$cluster.functions <- makeClusterFunctionsSlurm(template = tmpl)

radars        <- c("nlhrw", "nldhl")
seasons       <- c("autumn", "spring")
env_samplings <- c("dynamic")
metrics       <- c(
  "regr.rmse", "regr.rsq",
  "regr.peaknights", "regr.peaknightslowalt",
  "regr.propmigrtt", "regr.propmiglowaltrtt",
  "regr.peakhours",  "regr.peakhourslowalt"
)

addAlgorithm("hpo", fun = function(job, data, instance,
                                   radar, season, sampling, metric, ...) {
  library(murmuR)
  do_hpo_mbo(radar, season, sampling, metric = metric, test = FALSE)
})

design <- CJ(radar = radars, season = seasons, sampling = env_samplings, metric = metrics)

addProblem("dummy", fun = function(...) list())
addExperiments(
  prob.designs = list(dummy = data.table(dummy = NA)),
  algo.designs = list(hpo = design)
)

submitJobs(resources = list(template = tmpl))
