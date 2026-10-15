library(dplyr)
library(tidyr)
library(data.table)
library(batchtools)
library(microbenchmark)
#remotes::install_github("jiapivialiu/trendfilter")
library(trendfilter)
library(ggplot2)
library(purrr)

path <- here::here("src", "exp-true-theta")
data_generator_path <- file.path(path, "generate_data.R")
design_solver_path <- file.path(path, "design_solver.R")
library_list <- c("trendfilter", "data.table", "dplyr", "tidyr", "testthat", "batchtools", "microbenchmark")

source(data_generator_path)
source(design_solver_path)

exp_path <- here::here(path, "exp-true-acc11")
#exp_acc <- makeExperimentRegistry(
#  file.dir = exp_path, packages = library_list, 
#  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T)
exp_acc$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# Design experiment problems
addProblem(name = "prob_design", fun = data_generator, cache = TRUE, seed = NULL)
addAlgorithm(name = "algo_design", fun = linear_system_solver)
addExperiments(prob_list, algo_list, repls = 1L, combine = 'crossprod')

# Summarize the experiments
summarizeExperiments(by = c("len", "design_scale", "k", "linear_solver", "seed"))
summarizeExperiments(by = c("len"))

# Run the experiments and check status
getStatus()

# Submit jobs for the experiments
submitJobs()

# Save reduced results ------
res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
res$Rel_SMSE    <- map(res$result, ~ .x$res_list$Rel_SMSE)
res$SMSE    <- map(res$result, ~ .x$res_list$SMSE)
res$Rel_SMAE    <- map(res$result, ~ .x$res_list$Rel_SMAE)
res$SMAE    <- map(res$result, ~ .x$res_list$SMAE)
res$runtime <- map(res$result, ~ .x$res_list$runtime)
res$Max_Abs_Err    <- map(res$result, ~ .x$res_list$Max_Abs_Err)
res$Proportion_Error    <- map(res$result, ~ .x$res_list$Proportion_Error)
res$SD_Threshold    <- map(res$result, ~ .x$res_list$SD_Threshold)
res$MAE_Derivative   <- map(res$result, ~ .x$res_list$MAE_Derivative)

results <- unwrap(res[,-c("result")])

saveRDS(results, here::here("data", "results.rds"))
#results <- readRDS(here::here(path, "results10.rds"))

#source(here::here(path, "plotting.R"))
