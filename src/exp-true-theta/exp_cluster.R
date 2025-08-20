library(dplyr)
library(tidyr)
library(data.table)
#library(testthat)
library(batchtools)
library(microbenchmark)
#remotes::install_github("jiapivialiu/trendfilter")
library(trendfilter)
library(ggplot2)
library(purrr)

path <- here::here() # local path: path <- here::here("src", "exp-true-theta")
data_generator_path <- file.path(path, "generate_data.R")
design_solver_path <- file.path(path, "design_solver.R")
library_list <- c("trendfilter", "data.table", "dplyr", "tidyr", "testthat", "batchtools", "microbenchmark")

source(data_generator_path)
source(design_solver_path)

#seed <- 221
#exp_path <- here::here(path, "exp-true-acc3")
#exp_acc <- makeExperimentRegistry(
#  file.dir = exp_path, seed = seed, packages = library_list, 
#  source = c(data_generator_path, design_solver_path))
#exp_acc$cluster.functions <- makeClusterFunctionsSLURM("batchtools.slurm.tmpl")
##exp_acc <- loadRegistry(exp_path, writeable = T) 
## local setup: exp_acc$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)
#
#
#seed <- 317
#exp_path <- here::here(path, "exp-true-acc4")
##exp_acc <- makeExperimentRegistry(
##  file.dir = exp_path, seed = seed, packages = library_list, 
##  source = c(data_generator_path, design_solver_path))
#exp_acc$cluster.functions <- makeClusterFunctionsSLURM("batchtools.slurm.tmpl")
#exp_acc <- loadRegistry(exp_path, writeable = T) 

#seed <- 105; Chol's seed is different to QR and KF
exp_path <- here::here(path, "exp-true-acc5")
#exp_acc <- makeExperimentRegistry(
#  file.dir = exp_path, seed = seed, packages = library_list, 
#  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T) 
# local config: exp_acc$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# use this: original exp design
exp_path <- here::here(path, "exp-true-acc6")
exp_acc <- makeExperimentRegistry(
  file.dir = exp_path, packages = library_list, 
  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T) 

# designscale .5~.9: 0.9000 0.8748 0.8328 0.7487 0.5000
#seed <- 105
exp_path <- here::here(path, "exp-true-acc7")
exp_acc <- makeExperimentRegistry(
  file.dir = exp_path, seed = seed, packages = library_list, 
  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T) 

# use this: latest exp design
exp_path <- here::here(path, "exp-true-acc8")
#exp_acc <- makeExperimentRegistry(
#  file.dir = exp_path, packages = library_list, 
#  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T) 

exp_path <- here::here(path, "exp-true-acc9")
exp_acc <- makeExperimentRegistry(
  file.dir = exp_path, packages = library_list, 
  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T)
exp_acc$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# local exp:
exp_path <- here::here(path, "exp-true-acc10")
#exp_acc <- makeExperimentRegistry(
#  file.dir = exp_path, packages = library_list, 
#  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T)

# final set local:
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

# cholesky's solver
#addProblem(name = "prob_design", fun = data_generator, cache = TRUE, seed = seed)
#addAlgorithm(name = "algo_design", fun = linear_system_solver)
#addExperiments(prob_list4, algo_list2, repls = 1L, combine = 'crossprod')


# Summarize the experiments
summarizeExperiments(by = c("len", "design_scale", "k", "linear_solver", "seed"))
summarizeExperiments(by = c("len"))

# Run the experiments and check status
getStatus()

# Submit jobs for the experiments

#jobs_kf <- findExperiments(algo.pars = (linear_solver == "kf"))
#jobs_qr <- findExperiments(algo.pars = (linear_solver == "qr"))

# submit on cluster: specify resources required ----

# short size: okay
submitJobs(jobs_kf_short6, resources = list(ncpus = 1, walltime = "4:00:00", memory = "16G"))
submitJobs(jobs_qr_short6, resources = list(ncpus = 1, walltime = "4:00:00", memory = "16G"))

# submit individuals
submitJobs(1142, resources = list(ncpus = 1, walltime = "16:00:00", memory = "64G"))
submitJobs(1141, resources = list(ncpus = 1, walltime = "16:00:00", memory = "64G"))

# local submit:
submitJobs(jobs_kf1)

# Save reduced results ------
res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
#res$RErr    <- map(res$result, ~ .x$res_list$RErr)
#res$AbsErr    <- map(res$result, ~ .x$res_list$AbsErr)
#res$Err    <- map(res$result, ~ .x$res_list$Err)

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
#id_repl <- getJobTable() %>% select(job.id, repl)
#results <- left_join(results, id_repl) 

saveRDS(results, here::here(exp_path, "results11.rds"))

exp_path <- here::here(path, "exp-true-acc10")
results <- readRDS(here::here(path, "results10.rds"))

#source(here::here(path, "plotting.R"))

# get repl number
getJobTable() %>% select(job.id, repl)


