# load dependent libraries and source functions ----
source(here::here("src/load_functions.R"))
data_generator_path <- here::here("src/exp/generate_data.R")
source(data_generator_path)
solver_path <- here::here("src/exp/design_algos.R")
source(solver_path)

# make and load the experimental registry ----
exp_dir <- here::here("src/exp/")
exp_id <- "1112"
pilot_exp_dir <- paste(exp_dir, "pilot-exp", exp_id, sep="")

#makeExperimentRegistry(
#  file.dir = pilot_exp_dir, seed = 822,
#  packages = c("trendfilter", "data.table", "dplyr", "tidyr", "testthat", "batchtools", "microbenchmark"),
#  source = c(data_generator_path, solver_path)
#)
pilot_exp <- loadRegistry(pilot_exp_dir, writeable = T)
# set the number of cores
pilot_exp$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# create experiments ----
addProblem(name = "prob_design_pilot", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 10, combine = 'crossprod')

## summarize all experiments ----
summarizeExperiments(by = c("len", "k", "linear_solver", "lambda_max_scale"))
summarizeExperiments()

## run tests ----
source(here::here("src/exp/tests.R"))

## submit jobs ----
getStatus()

short_signals <- findExperiments(prob.pars = (len <= 1e3L))$job.id 
long_signals <- findExperiments(prob.pars = (len > 1e3L))$job.id 
submitJobs(ids = short_signals)
submitJobs(ids = long_signals)

## checkout submitted jobs ----
getStatus()
#submitJobs(findExpired())
#removeExperiments(1:568)
#findErrors()
#getErrorMessages()

## save reduced results ----
source(paste(exp_dir, "process_results.R", sep=""))

res_file_path <- paste(exp_dir, "processed_results", exp_id, ".RDS", sep="")

# process results and save reduced results to the `res_file_path`
res <- process_results(res_file_path)
head(res)
dim(res)
#res_file_path <- paste(exp_dir, "processed_results", exp_id, ".RDS", sep="")
#res <- readRDS(res_file_path)

## visualize results ----
visualize_runtime(res, TRUE, "small")
visualize_mse(res, TRUE, "large")
visualize_mae(res, TRUE, "large")

# cluster code -----------------------------------------------------------
remotes::install_github("glmgen/trendfilter", ref="ol/kf-linear", auth_token="my_token")
#remotes::install_github("glmgen/trendfilter@ol/kf-linear", auth_token = "my_token")

library(data.table)
library(dplyr)
library(tidyr)
library(batchtools)
library(microbenchmark)
library(trendfilter)
library(here)
source(here::here("generate_data.R"))
source(here::here("design_algos.R"))
source(here::here("tests.R"))
source(here::here("results.R"))

kf_exp_runtime <- makeExperimentRegistry(
  file.dir = here::here("exp-pilot-1209"), seed = 1209,
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("generate_data.R"), 
             here::here("design_algos.R"))
)
kf_exp_runtime <- loadRegistry(here::here("exp-pilot-1209"), writeable = T)

addProblem(name = "prob_design_pilot", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 10, combine = 'crossprod')

summarizeExperiments(by = c("len", "k", "linear_solver"))
getStatus()

jobs_kf <- findExperiments(algo.pars = (method == "kf"))
jobs_qr <- findExperiments(algo.pars = (method == "qr"))
submitJobs(jobs_kf, resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(jobs_qr, resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))

res <- process_results("results.RDS")

# check progress: 
#squeue --user=jiaping9

# download to current dir
# scp jiaping9@cedar.computecanada.ca:scratch/results.R .
