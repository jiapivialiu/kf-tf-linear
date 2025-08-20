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

source(data_generator_path)
source(design_solver_path)


len_seq <- ceiling(exp(seq(log(1e3L), log(1e5L), length = 20)))
# 1000   1275   1624   2070   2637   3360   4282   5456   6952   8859  11289  14385  18330  23358  29764  37927  48330  61585  78476 100001
design_scale_seq <- round(exp(1/(seq(1/log(.9), 1/log(.5), length=10))), 4)
# 0.9000 0.8902 0.8782 0.8634 0.8444 0.8194 0.7847 0.7338 0.6519 0.5000

len <- 10000
k <- 5# 2:7
design_scale <- 0.6 #

seed <- 336
dat <- data_generator(len=len, k=k, design_scale=design_scale, lambda=1, seed=seed)

theta_chol <- trendfilter:::linear_single_solve_test(3, dat$y, dat$w, dat$x, dat$lambda, dat$mn)
theta_kf <- trendfilter:::linear_single_solve_test(2, dat$y, dat$w, dat$x, dat$lambda, dat$mn)
theta_qr <- trendfilter:::linear_single_solve_test(1, dat$y, dat$w, dat$x, dat$lambda, dat$mn)

example_dat <- data.table(
  x = dat$x,
  truth = dat$theta,
  KF = theta_kf,
  Cholesky = theta_chol,
  QR = theta_qr
)
p1 <- example_dat %>%
  pivot_longer(KF:QR, 
               names_to = "linear_solver", 
               values_to = "theta") %>%
  group_by(linear_solver) %>%
  ggplot() +
  geom_point(aes(x=x, y=truth), alpha=0.2) +
  geom_line(aes(x=x, y = theta, col=linear_solver)) +
  facet_grid(linear_solver ~ ., scales = "free") +
  scale_colour_manual(values = cbPalette[-1]) +
  labs(y = "Estimates", color="Linear solver") + 
  theme_bw() +
  theme(legend.position="none")

p2 <- example_dat %>%
  pivot_longer(KF:QR, 
               names_to = "linear_solver", 
               values_to = "theta") %>%
  group_by(linear_solver) %>%
  filter(x<1000) %>%
  ggplot() +
  geom_point(aes(x=x, y=truth), alpha=0.2) +
  geom_line(aes(x=x, y = theta, col=linear_solver)) +
  facet_grid(linear_solver ~ ., scales = "free") +
  scale_colour_manual(values = cbPalette[-1]) +
  labs(y = "Estimates", color="Linear solver") + 
  theme_bw() +
  theme(legend.position="none")

library(gridExtra)
grid.arrange(p1, p2, ncol=2, g_legend(p1))


library(patchwork)
p1 + p2 + plot_layout(guides = "collect") #&theme(legend.position = "bottom")

p1_clean <- p1 + theme(strip.text.y = element_blank()) + 
  scale_y_continuous(labels = label_log(digits = 2)) 
p2_clean <- p2 + labs(y = NULL) +
  scale_y_continuous(labels = label_log(digits = 2))
p1_clean + p2_clean 

# kappa:
Dkx <- dspline::d_mat(k, dat$x, FALSE)
DtDkx <- Matrix::crossprod(Dkx)
w <- rep(1/len, len)
A <- diag(w) + 1 * DtDkx
kappa(A)





# -------

plot(dat$x, dat$theta)
lines(dat$x, theta_chol, col="orange")
lines(dat$x, theta_kf, col="red")
lines(dat$x, theta_qr, col="green")

plot(dat$x, theta_chol, col="orange")
plot(dat$x, theta_kf, col="red")
plot(dat$x, theta_qr, col="green")

mod_chol <- linear_system_solver(instance=dat, linear_solver="chol", tol=1e-2)
mod_kf <- linear_system_solver(instance=dat, linear_solver="kf", tol=1e-2)
mod_qr <- linear_system_solver(instance=dat, linear_solver="qr", tol=1e-2)
mod_chol$Max_Abs_Err < mod_chol$SD_Threshold * 3
mod_kf$Max_Abs_Err < mod_kf$SD_Threshold * 3
mod_qr$Max_Abs_Err < mod_qr$SD_Threshold * 3

mod_chol$Proportion_Error
mod_kf$Proportion_Error
mod_qr$Proportion_Error




# cluster ---
jobs_qr <- findExperiments(prob.pars = (k == 4 && len < 1e4 && design_scale == .5 && seed == 105), algo.pars = (linear_solver == "qr"))
jobs_kf <- findExperiments(prob.pars = (k == 4 && len < 1e4 && design_scale == .5 && seed == 105), algo.pars = (linear_solver == "kf"))
jobs_chol <- findExperiments(prob.pars = (k == 4 && len < 1e4 && design_scale == .5 && seed == 105), algo.pars = (linear_solver == "chol"))

submitJobs(setdiff(jobs_qr,findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "16G"))
submitJobs(setdiff(jobs_kf,findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "16G"))
submitJobs(setdiff(jobs_chol,findDone()), resources = list(ncpus = 1, walltime = "8:00:00", memory = "16G"))

sample(1:1000,5)


f1 <- function(k, x, theta, lambda) {
  Dkx <- dspline::d_mat(k, x, FALSE)
  #DtDkx <- Matrix::crossprod(Dkx)
  #A <- diag(w) + lambda * DtDkx 
  #b <- A %*% theta
  #b <- b[,1]
  #y <- b * len # divided by w=1/n on both sides
  y <- Matrix::crossprod(Dkx, Dkx %*% theta)
  y <- as.numeric(lambda * y + theta)
  return(y)
}

f2 <- function(k, x, theta, lambda) {
  Dkx <- dspline::d_mat(k, x, FALSE)
  DtDkx <- Matrix::crossprod(Dkx)
  #A <- diag(w) + lambda * DtDkx 
  #b <- A %*% theta
  #b <- b[,1]
  #y <- b * len # divided by w=1/n on both sides
  y <- as.numeric(DtDkx %*% theta * lambda + theta)
  return(y)
}

set.seed(1114)
y1 <- f1(2, 1:10, sin(1:10), 1)
y2<- f2(2, 1:10, sin(1:10), 1)

microbenchmark::microbenchmark(y1, y2,times=3 )
