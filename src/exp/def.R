# load functions
source(here::here("src/load_functions.R"))
data_generator_path <- here::here("src/exp/generate_data.R")
solver_path <- here::here("src/exp/design_algos.R")
source(data_generator_path)
source(solver_path)


# example ---- 
set.seed(1101)
dat <- data_generator(len = 1000L, k = 2L, 
                      equal_design = TRUE, noise_scale = 0.2, 
                      even_weights = TRUE, 
                      zero_adj_mean = TRUE, 
                      signal_shape = "sine")
problem_solver(instance = dat, linear_solver = "qr")
problem_solver(instance = dat, linear_solver = "kf")

# run some replicates and see if KF returns NAs
seed <- 900
while(seed < 950) {
  set.seed(seed)
  dat <- data_generator(len = 1000L, k = 3L, 
                        equal_design = TRUE, noise_scale = 0.2, 
                        even_weights = TRUE, 
                        zero_adj_mean = TRUE, 
                        signal_shape = "sine")
  mod1 <- problem_solver(instance = dat, linear_solver = "qr")
  mod2 <- problem_solver(instance = dat, linear_solver = "kf")
  if (is.na(mod2$MSE)) {
    print(paste("The seed causing overflow is ", seed, sep=""))
    break
  }
  seed <- seed + 1
}

plot(dat$x, dat$y)

# uncomment the `theta` output in `problem_solver` to display the results
#mod1$theta
#mod2$theta
#range(mod1$theta-mod2$theta)
#range(solve(mod2$A, mod2$b) - mod1$theta)
