# load dependent libraries and source functions ----
source(here::here("src/load_functions.R"))
data_generator_path <- here::here("src/exp/generate_data.R")
source(data_generator_path)
solver_path <- here::here("src/exp/design_algos.R")
source(solver_path)

seed_id <- 118
nrepls <- 10

# problem design ----
prob_pilot <- data.table::CJ(
  len = floor(exp(seq(log(1e2L), log(1e4L), length = 10))),
  k = 2:4,
  rho_scale = c(.00001, .0001, .001)
)

# generate samples ----
data_list <- vector("list", nrow(prob_pilot)) # 90 items
for (i in 1:nrow(prob_pilot)) {
  len <- prob_pilot[i]$len
  k <- prob_pilot[i]$k
  rho_scale <- prob_pilot[i]$rho_scale
  data_list[[i]] <- vector("list", nrepls) # 5 replicates

  for (j in 1:nrepls) {
    seed <- seed_id + j
    set.seed(seed)
    data_list[[i]][[j]] <- data_generator(len = len, k = k, lambda_max_scale = rho_scale)
  }
}
exp_dir <- here::here("src/exp/")
saveRDS(data_list, paste(exp_dir, "data_manual_exp.RDS", sep=""))
length(data_list)
length(data_list[[1]])


# solve problems ----
start_time <- Sys.time()  # Record the start time

res_list <- data_list
for (i in 1:nrow(prob_pilot)) {
  for (j in 1:nrepls) {
    res_list[[i]][[j]]$theta_kf <- problem_solver(instance=res_list[[i]][[j]], linear_solver="kf")
    res_list[[i]][[j]]$theta_qr <- problem_solver(instance=res_list[[i]][[j]], linear_solver="qr")
  }
}
saveRDS(res_list, paste(exp_dir, "res_manual_exp.RDS", sep=""))

end_time <- Sys.time()  # Record the end time
runtime <- end_time - start_time 
print(runtime) 


# analyze results ----
res_manual <- readRDS(paste(exp_dir, "res_manual_exp.RDS", sep=""))
reduced_res_manual <- data.table(prob_pilot, kf_runtime = 0, qr_runtime = 0,
                                 kf_mse = 0, qr_mse = 0, kf_mae = 0, qr_mae = 0,
                                 kf_rho = 0, qr_rho = 0)

kf_rho <- vector("list", nrow(prob_pilot)) # 90 items
qr_rho <- vector("list", nrow(prob_pilot)) # 90 items
for(i in 1:nrow(prob_pilot)) {
  kf_runtime <- 0
  qr_runtime <- 0
  kf_mse <- 0
  qr_mse <- 0
  kf_mae <- 0
  qr_mae <- 0
  kf_rho[[i]] <- vector("list", 5) # 5 replicates
  qr_rho[[i]] <- vector("list", 5) # 5 replicates
  mean_kf_rho <- 0
  mean_qr_rho <- 0
  for(j in 1:nrepls) {
    kf_runtime <- kf_runtime + res_manual[[i]][[j]]$theta_kf$runtime
    kf_mse <- kf_mse + res_manual[[i]][[j]]$theta_kf$MSE
    kf_mae <- kf_mae + res_manual[[i]][[j]]$theta_kf$MAE
    kf_rho[[i]][[j]] <- res_manual[[i]][[j]]$theta_kf$rho
    mean_kf_rho <- mean_kf_rho + res_manual[[i]][[j]]$theta_kf$rho
    
    qr_runtime <- qr_runtime + res_manual[[i]][[j]]$theta_qr$runtime
    qr_mse <- qr_mse + res_manual[[i]][[j]]$theta_qr$MSE
    qr_mae <- qr_mae + res_manual[[i]][[j]]$theta_qr$MAE
    qr_rho[[i]][[j]] <- res_manual[[i]][[j]]$theta_qr$rho
    mean_qr_rho <- mean_qr_rho + res_manual[[i]][[j]]$theta_kf$rho
  }
  
  reduced_res_manual$kf_runtime[i] <- kf_runtime / 5
  reduced_res_manual$kf_mse[i] <- kf_mse / 5
  reduced_res_manual$kf_mae[i] <- kf_mae / 5
  reduced_res_manual$kf_rho[i] <- mean_kf_rho / 5
  
  reduced_res_manual$qr_runtime[i] <- qr_runtime / 5
  reduced_res_manual$qr_mse[i] <- qr_mse / 5
  reduced_res_manual$qr_mae[i] <- qr_mae / 5
  reduced_res_manual$qr_rho[i] <- mean_qr_rho / 5
}

head(reduced_res_manual)
saveRDS(reduced_res_manual, paste(exp_dir, "reduced_res_manual_exp.RDS", sep=""))



  
  


