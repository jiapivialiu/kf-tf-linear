# load dependent libraries and source functions ----
source(here::here("src/load_functions.R"))
data_generator_path <- here::here("src/exp/generate_data.R")
source(data_generator_path)
solver_path <- here::here("src/exp/design_algos.R")
source(solver_path)

# make and load the experimental registry ----
exp_dir <- here::here("src/exp/")
<<<<<<< HEAD
exp_id <- "1112"
pilot_exp_dir <- paste(exp_dir, "pilot-exp", exp_id, sep="")

#makeExperimentRegistry(
#  file.dir = pilot_exp_dir, seed = 822,
#  packages = c("trendfilter", "data.table", "dplyr", "tidyr", "testthat", "batchtools", "microbenchmark"),
#  source = c(data_generator_path, solver_path)
#)
=======
exp_id <- "1203"
pilot_exp_dir <- paste(exp_dir, "pilot-exp", exp_id, sep="")

makeExperimentRegistry(
  file.dir = pilot_exp_dir, 
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", "testthat", "batchtools", "microbenchmark"),
  source = c(data_generator_path, solver_path)
)
>>>>>>> bc50cd7 (update manuscript a bit)
pilot_exp <- loadRegistry(pilot_exp_dir, writeable = T)
# set the number of cores
pilot_exp$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# create experiments ----
<<<<<<< HEAD
addProblem(name = "prob_design_pilot", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 10, combine = 'crossprod')

## summarize all experiments ----
summarizeExperiments(by = c("len", "k", "linear_solver", "lambda_max_scale"))
=======
addProblem(name = "prob_design_pilot", fun = data_generator, cache = TRUE, seed = 251)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 3, combine = 'crossprod')

## summarize all experiments ----
summarizeExperiments(by = c("len", "k", "linear_solver", "signal_shape", "equal_design"))
>>>>>>> bc50cd7 (update manuscript a bit)
summarizeExperiments()

## run tests ----
source(here::here("src/exp/tests.R"))

## submit jobs ----
getStatus()

<<<<<<< HEAD
short_signals <- findExperiments(prob.pars = (len <= 1e3L))$job.id 
long_signals <- findExperiments(prob.pars = (len > 1e3L))$job.id 
submitJobs(ids = short_signals)
submitJobs(ids = long_signals)
=======
short_signals <- findExperiments(prob.pars = (len <= 1e4L))$job.id 
long_signals <- findExperiments(prob.pars = (len > 1e4L))$job.id 
submitJobs(ids = setdiff(short_signals, findDone()$job.id))
submitJobs(ids = setdiff(long_signals, findDone()$job.id))
>>>>>>> bc50cd7 (update manuscript a bit)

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
<<<<<<< HEAD
#res_file_path <- paste(exp_dir, "processed_results", exp_id, ".RDS", sep="")
#res <- readRDS(res_file_path)

## visualize results ----
visualize_runtime(res, TRUE, "small")
visualize_mse(res, TRUE, "large")
visualize_mae(res, TRUE, "large")

# cluster code -----------------------------------------------------------
remotes::install_github("glmgen/trendfilter", ref="ol/kf-linear", auth_token="my_token")
#remotes::install_github("glmgen/trendfilter@ol/kf-linear", auth_token = "my_token")
=======

# load the processed results
res_file_path <- paste(exp_dir, "processed_results", exp_id, ".RDS", sep="")
res <- readRDS(res_file_path)

## visualize results ----
visualize_runtime(res %>% filter(equal_design == FALSE), TRUE, "small")
visualize_mse(res %>% filter(signal_shape=="adj_sine"), TRUE, "small")
visualize_mae(res %>% filter(signal_shape=="adj_sine"), TRUE, "small")

# cluster code -----------------------------------------------------------
remotes::install_github("glmgen/trendfilter", ref="ol/kf-linear", auth_token="my_token")
>>>>>>> bc50cd7 (update manuscript a bit)

library(data.table)
library(dplyr)
library(tidyr)
library(batchtools)
library(microbenchmark)
library(trendfilter)
library(here)
source(here::here("generate_data.R"))
source(here::here("design_algos.R"))
<<<<<<< HEAD
source(here::here("tests.R"))
source(here::here("results.R"))

kf_exp_runtime <- makeExperimentRegistry(
  file.dir = here::here("exp-pilot-1209"), seed = 1209,
=======
#source(here::here("tests.R"))
#source(here::here("results.R"))

kf_exp <- makeExperimentRegistry(
  file.dir = here::here("KF-exp-1203"), seed = 1203,
>>>>>>> bc50cd7 (update manuscript a bit)
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("generate_data.R"), 
             here::here("design_algos.R"))
)
<<<<<<< HEAD
kf_exp_runtime <- loadRegistry(here::here("exp-pilot-1209"), writeable = T)

addProblem(name = "prob_design_pilot", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 10, combine = 'crossprod')

summarizeExperiments(by = c("len", "k", "linear_solver"))
getStatus()

jobs_kf <- findExperiments(algo.pars = (method == "kf"))
jobs_qr <- findExperiments(algo.pars = (method == "qr"))
=======
kf_exp <- loadRegistry(here::here("KF-exp-1203"), writeable = T)

addProblem(name = "prob_design_short", fun = data_generator, cache = TRUE, seed = 718)
addProblem(name = "prob_design_long", fun = data_generator, cache = TRUE, seed = 718)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 10, combine = 'crossprod')

summarizeExperiments(by = c("len", "k", "design_scale", "linear_solver"))
getStatus()

# short length problems -------
jobs_kf_short <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short")

jobs_kf_short10 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 0))
jobs_kf_short20 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 0))
jobs_kf_short30 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 0))
jobs_kf_short40 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 0))

jobs_kf_short11 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 1))
jobs_kf_short21 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 1))
jobs_kf_short31 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 1))
jobs_kf_short41 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 1))

jobs_kf_short12 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 3))
jobs_kf_short22 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 3))
jobs_kf_short32 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 3))
jobs_kf_short42 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 3))

jobs_kf_short13 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 7))
jobs_kf_short23 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 7))
jobs_kf_short33 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 7))
jobs_kf_short43 <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 7))

jobs_qr_short <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short")

jobs_qr_short10 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 0))
jobs_qr_short20 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 0))
jobs_qr_short30 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 0))
jobs_qr_short40 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 0))
jobs_qr_short11 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 1))
jobs_qr_short21 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 1))
jobs_qr_short31 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 1))
jobs_qr_short41 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 1))
jobs_qr_short12 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 3))
jobs_qr_short22 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 3))
jobs_qr_short32 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 3))
jobs_qr_short42 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 3))
jobs_qr_short13 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 1 && design_scale == 7))
jobs_qr_short23 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 2 && design_scale == 7))
jobs_qr_short33 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 3 && design_scale == 7))
jobs_qr_short43 <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_short", prob.pars = (k == 4 && design_scale == 7))


submitJobs(setdiff(jobs_qr_short10, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short20, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short30, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short40, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short11, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short21, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short31, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short41, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short12, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short22, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short32, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short42, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short13, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short23, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short33, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr_short43, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))


# long length problems -------
jobs_kf_long <- findExperiments(algo.pars = (linear_solver == "kf"), prob.name = "prob_design_long")
jobs_qr_long <- findExperiments(algo.pars = (linear_solver == "qr"), prob.name = "prob_design_long")
>>>>>>> bc50cd7 (update manuscript a bit)
submitJobs(jobs_kf, resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(jobs_qr, resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))

res <- process_results("results.RDS")

# check progress: 
#squeue --user=jiaping9

# download to current dir
# scp jiaping9@cedar.computecanada.ca:scratch/results.R .
