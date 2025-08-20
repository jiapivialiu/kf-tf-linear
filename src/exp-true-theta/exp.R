library(dplyr)
library(tidyr)
library(data.table)
library(testthat)
library(batchtools)
library(microbenchmark)
library(trendfilter)

# Shared path and list for experiment files
path <- here::here("src", "exp-true-theta")
data_generator_path <- file.path(path, "generate_data.R")
design_solver_path <- file.path(path, "design_solver.R")
library_list <- c("trendfilter", "data.table", "dplyr", "tidyr", "testthat", "batchtools", "microbenchmark")

source(data_generator_path)
source(design_solver_path)

############## Experiment: Accuracy 1 ##############
# Create experiment registry
exp_path <- here::here("src", "exp-true-theta", "exp-true-acc1")
#exp_acc <- makeExperimentRegistry(
#  file.dir = exp_path, seed = 429, packages = library_list, 
#  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T)
exp_acc$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# Design experiment problems
addProblem(name = "prob_design_pilot", fun = data_generator, cache = TRUE, seed=429)
addAlgorithm(name = "algo_design", fun = linear_system_solver)
addExperiments(prob_list, algo_list, repls = 10L, combine = 'crossprod')

addProblem(name = "prob_design", fun = data_generator, cache = TRUE, seed=429)
addAlgorithm(name = "algo_design", fun = linear_system_solver)
addExperiments(prob_list, algo_list, repls = 10L, combine = 'crossprod')

addProblem(name = "prob_design_long", fun = data_generator, cache = TRUE, seed=429)
addAlgorithm(name = "algo_design", fun = linear_system_solver)
addExperiments(prob_list, algo_list, repls = 10L, combine = 'crossprod')

# Summarize the experiments
summarizeExperiments(by = c("len", "k", "design_scale", "linear_solver"))
summarizeExperiments()

# Run the experiments and check status
getStatus()

submitJobs()


############## Experiment: Accuracy 2 ##############
# Create experiment registry
exp_path <- here::here("src", "exp-true-theta", "exp-true-acc2")
exp_acc <- makeExperimentRegistry(
  file.dir = exp_path, seed = 610, packages = library_list, 
  source = c(data_generator_path, design_solver_path))
exp_acc <- loadRegistry(exp_path, writeable = T)
exp_acc$cluster.functions <- makeClusterFunctionsMulticore(ncpus = 8)

# Design experiment problems
addProblem(name = "prob_design", fun = data_generator, cache = TRUE, seed=610)
addAlgorithm(name = "algo_design", fun = linear_system_solver)
addExperiments(prob_list2, algo_list, repls = 10L, combine = 'crossprod')

summarizeExperiments(by = c("len", "design_scale", "linear_solver"))
summarizeExperiments()


# Run the experiments and check status
getStatus()

submitJobs(3001:4000)

############## Results ############## 
# Check the results
res <- ijoin(
  getJobPars(ids=findDone()),
  reduceResultsDataTable(ids=findDone(), fun = function(x) list(res_list = x))
)
for(i in 1:nrow(res)){
  res$RErr[[i]] <- res$result[[i]]$res_list$RErr
  res$runtime[[i]] <- res$result[[i]]$res_list$runtime
  res$RRes[[i]] <- res$result[[i]]$res_list$RRes
  res$SMSE[[i]] <- res$result[[i]]$res_list$sMSE
}
results <- unwrap(res[,-"result"])
saveRDS(results, here::here(exp_path, "results.rds"))

# plot the res_rerr results using boxplot
results %>%
  group_by(len, linear_solver) %>%
  summarise(RErr = median(RErr, na.rm = TRUE)) %>%
  ggplot(aes(x = len, y = RErr)) +
  geom_line(aes(color = linear_solver)) +
  scale_color_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Relative Error by Linear Solver", x = "Design Size", 
       y = "Relative Error") +
  theme_bw()

results %>%
  ggplot(aes(x = as.factor(len), y = RErr)) +
  geom_boxplot(aes(fill = linear_solver)) +
  scale_fill_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Relative Error by Linear Solver", x = "Design Size", 
       y = "Relative Error") +
  theme_bw()

# runtimes
results %>%
  ggplot(aes(x = as.factor(len), y = runtime/1e6, fill = linear_solver)) +
  geom_boxplot() +
  scale_fill_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Runtime by Linear Solver", x = "Design Size", 
       y = "Runetime in seconds") +
  theme_bw()
