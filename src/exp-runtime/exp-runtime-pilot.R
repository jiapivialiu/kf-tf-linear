source(here::here("src/load_functions.R"))
source(here::here("src/exp-runtime/generate_data-runtime.R"))
source(here::here("src/exp-runtime/design_algos-runtime.R"))

#kf_exp_runtime <- makeExperimentRegistry(
#  file.dir = here::here("src/exp-runtime/runtime-pilot"), seed = 1001,
#  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
#               "testthat", "batchtools", "microbenchmark"),
#  source = c(here::here("src/exp-runtime/generate_data-runtime.R"), 
#             here::here("src/exp-runtime/design_algos-runtime.R"))
#)
#kf_exp_runtime <- makeExperimentRegistry(
#  file.dir = here::here("src/exp-runtime/runtime-pilot"), seed = 1001)
kf_exp_runtime <- loadRegistry(here::here("src/exp-runtime/runtime-pilot"), writeable = T)
kf_exp_runtime$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# create experiments ----
addProblem(name = "prob_design", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 5, combine = 'crossprod')

#pilot <- findExperiments(prob.name = "prob_design", algo.name = "algo_design")

## summarize all experiments ----
summarizeExperiments(by = c("len", "method"))
summarizeExperiments()

getStatus()

submitJobs()

submitJobs(findExpired())

removeExperiments(1:568)



findErrors()
getErrorMessages()

## save reduced results ----
res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$result[[i]] <- res$result[[i]]$res_list$runtime
}
runtimes <- unwrap(res)
colnames(runtimes)[8] <- "runtime"
saveRDS(runtimes, "src/exp-runtime/kf_runtime-pilot.RDS")

summarizeExperiments(findDone(), by = c("nlambda", "len", "method"))



# pilot 2 -----
kf_exp_runtime2 <- makeExperimentRegistry(
  file.dir = here::here("src/exp-runtime/runtime-pilot2"), seed = 1236,
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("src/exp-runtime/generate_data-runtime.R"), 
             here::here("src/exp-runtime/design_algos-runtime.R"))
)
kf_exp_runtime2 <- loadRegistry(here::here("src/exp-runtime/runtime-pilot2"), writeable = T)
kf_exp_runtime2$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 4)

addProblem(name = "prob_design", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 5, combine = 'crossprod')

summarizeExperiments(by = c("len", "method", 'nlambda'))

getStatus()

submitJobs()


res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$result[[i]] <- res$result[[i]]$res_list$runtime
}
runtimes <- unwrap(res)
colnames(runtimes)[8] <- "runtime"
saveRDS(runtimes, "src/exp-runtime/kf_runtime-pilot2.RDS")


# pilot 3 -----
source(here::here("src/load_functions.R"))
source(here::here("src/exp-runtime/generate_data-runtime.R"))
source(here::here("src/exp-runtime/design_algos-runtime.R"))

kf_exp_runtime3 <- makeExperimentRegistry(
  file.dir = here::here("src/exp-runtime/runtime-pilot3"), seed = 1023,
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("src/exp-runtime/generate_data-runtime.R"), 
             here::here("src/exp-runtime/design_algos-runtime.R"))
)
kf_exp_runtime3 <- loadRegistry(here::here("src/exp-runtime/runtime-pilot3"), writeable = T)
kf_exp_runtime3$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

addProblem(name = "prob_design", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 5, combine = 'crossprod')

summarizeExperiments(by = c("len", "method"))

getStatus()

submitJobs()


res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$result[[i]] <- res$result[[i]]$res_list$runtime
}
runtimes <- unwrap(res)
colnames(runtimes)[7] <- "runtime"
saveRDS(runtimes, "src/exp-runtime/kf_runtime-pilot3.RDS")




# cluster code -----------------------------------------------------------
remotes::install_github("glmgen/trendfilter", ref="ol/kf-linear", auth_token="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")
#remotes::install_github("glmgen/trendfilter@ol/kf-linear", auth_token = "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")

library(data.table)
library(dplyr)
library(tidyr)
library(batchtools)
library(microbenchmark)
library(trendfilter)
library(here)
source(here::here("generate_data-runtime.R"))
source(here::here("design_algos-runtime.R"))

kf_exp_runtime <- makeExperimentRegistry(
  file.dir = here::here("runtime-pilot1"), seed = 1110,
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("generate_data-runtime.R"), 
             here::here("design_algos-runtime.R"))
)
kf_exp_runtime <- loadRegistry(here::here("runtime-pilot1"), writeable = T)

addProblem(name = "prob_design", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 10, combine = 'crossprod')

summarizeExperiments(by = c("len", "method"))
getStatus()

jobs_kf <- findExperiments(algo.pars = (method == "kf"))
jobs_qr <- findExperiments(algo.pars = (method == "sparse_qr"))
submitJobs(jobs_kf[-1:-50], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(jobs_qr[-1:-50], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))

# check progress: 
#squeue --user=jiaping9

res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$result[[i]] <- res$result[[i]]$res_list$runtime
}
runtimes <- unwrap(res)
saveRDS(runtimes, "runtime-pilot1.RDS")
# download to current dir
# scp jiaping9@cedar.computecanada.ca:scratch/runtime-pilot1.RDS .
# download to a home dir
# scp jiaping9@cedar.computecanada.ca:scratch/runtime-pilot1.RDS ..


## cluster exp 2 ----
kf_exp_runtime <- makeExperimentRegistry(
  file.dir = here::here("runtime-pilot2"), seed = 1042,
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("generate_data-runtime.R"), 
             here::here("design_algos-runtime.R"))
)
kf_exp_runtime <- loadRegistry(here::here("runtime-pilot2"), writeable = T)

addProblem(name = "prob_design", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 20, combine = 'crossprod')

summarizeExperiments(by = c("len", "method"))
getStatus()

jobs_kf <- findExperiments(algo.pars = (method == "kf"))
jobs_qr <- findExperiments(algo.pars = (method == "sparse_qr"))
submitJobs(setdiff(jobs_kf, findDone())[1:100], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_kf, findDone())[101:200], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_kf, findDone())[201:300], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_kf, findDone())[301:400], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))

submitJobs(setdiff(jobs_qr, findDone())[1:100], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr, findDone())[101:200], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr, findDone())[201:300], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr, findDone())[301:400], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))


res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$result[[i]] <- res$result[[i]]$res_list$runtime
}
runtimes <- unwrap(res)
saveRDS(runtimes, "runtime-pilot2.RDS")


## cluster exp 3 ----
remotes::install_github("glmgen/trendfilter", ref="ol/kf-linear", auth_token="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")

library(data.table)
library(dplyr)
library(tidyr)
library(batchtools)
library(microbenchmark)
library(trendfilter)
library(here)
source(here::here("generate_data-runtime.R"))
source(here::here("design_algos-runtime.R"))


kf_exp_runtime <- makeExperimentRegistry(
  file.dir = here::here("runtime-pilot3"), seed = 811,
  packages = c("trendfilter", "data.table", "dplyr", "tidyr", 
               "testthat", "batchtools", "microbenchmark"),
  source = c(here::here("generate_data-runtime.R"), 
             here::here("design_algos-runtime.R"))
)
kf_exp_runtime <- loadRegistry(here::here("runtime-pilot3"), writeable = T)

addProblem(name = "prob_design", fun = data_generator, cache = TRUE)
addAlgorithm(name = "algo_design", fun = problem_solver)
addExperiments(prob_list, algo_list, repls = 20, combine = 'crossprod')

summarizeExperiments(by = c("len", "method"))
getStatus()

jobs_kf2 <- findExperiments(algo.pars = (method == "kf"), prob.pars = (k == 2))
jobs_qr2 <- findExperiments(algo.pars = (method == "sparse_qr"), prob.pars = (k == 2))
submitJobs(setdiff(jobs_kf2, findDone())[1:100], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_kf2, findDone())[101:200], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_kf2, findDone())[201:300], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr2, findDone())[1:100], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr2, findDone())[101:200], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
submitJobs(setdiff(jobs_qr2, findDone())[201:300], resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
#jobs_kf3 <- findExperiments(algo.pars = (method == "kf"), prob.pars = (k == 3))
#jobs_qr3 <- findExperiments(algo.pars = (method == "sparse_qr"), prob.pars = (k == 3))
#submitJobs(setdiff(jobs_kf3, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))
#submitJobs(setdiff(jobs_qr3, findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "32G"))


res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$result[[i]] <- res$result[[i]]$res_list$runtime
}
runtimes <- unwrap(res)
saveRDS(runtimes, "runtime-pilot3.RDS")





