library(purrr)
library(dplyr)
library(tidyr)
library(data.table)
library(ggplot2)
library(testthat)
library(batchtools)
library(microbenchmark)
library(trendfilter)
library(patchwork)
library(scales)

cbPalette <- c("#999999", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

path <- here::here("src", "exp-true-theta")
data_generator_path <- file.path(path, "generate_data.R")
design_solver_path <- file.path(path, "design_solver.R")
source(data_generator_path)
source(design_solver_path)

############## Demonstrate the problematic behavior in an example ##############
len <- 10000L
k <- 5L
design_scale <- 0.6

seed <- 336
dat <- data_generator(len=len, k=k, design_scale=design_scale, lambda=1, seed=seed)

theta_qr <- trendfilter:::linear_single_solve_test(1, dat$y, dat$w, dat$x, dat$lambda, dat$mn)
theta_kf <- trendfilter:::linear_single_solve_test(2, dat$y, dat$w, dat$x, dat$lambda, dat$mn)
theta_chol <- trendfilter:::linear_single_solve_test(3, dat$y, dat$w, dat$x, dat$lambda, dat$mn)

example_dat <- data.table(
  x = dat$x,
  truth = dat$theta,
  KF = theta_kf,
  Cholesky = theta_chol,
  QR = theta_qr
)

# Display the estimates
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
  labs(y = "Estimates", color="Linear solver", x = "Design points") + 
  theme_bw() +
  theme(legend.position="none")

# Display the first 1000 estimates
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
  labs(y = "Estimates", color="Linear solver", x = "Design points") + 
  theme_bw() +
  theme(legend.position="none")

# Figure 3
p1_clean <- p1 + theme(strip.text.y = element_blank()) +
  scale_y_continuous(labels = label_log(digits = 2))
p2_clean <- p2 + labs(y = NULL) 
fig3 <- p1_clean + p2_clean 
print(fig3)
# save as pdf
ggsave(here::here("fig", "exp-example.pdf"), fig3, width = 10, height = 6)

# Compute the `kappa` value 
#Dkx <- dspline::d_mat(k, dat$x, FALSE)
#DtDkx <- Matrix::crossprod(Dkx)
#w <- rep(1/len, len)
#A <- diag(w) + 1 * DtDkx
#kappa(A) # time-consuming


############## Display the experimental results ##############
# Read the experimental results
results <- readRDS(here::here("data/results.rds"))

# Process results: drop NAs (jobs reaching time/memory limit), rename variables&levels, transform time units, compute success indicator
res_processed <- results %>%
  select(-job.id:-algorithm) %>%
  filter(!is.na(Rel_SMSE.1)) %>%
  mutate(Rel_SMSE = ifelse(is.na(Rel_SMSE.1), .Machine$double.xmax, Rel_SMSE.1),
         SMSE = ifelse(is.na(SMSE.1), .Machine$double.xmax, SMSE.1),
         Rel_SMAE = ifelse(is.na(Rel_SMAE.1), .Machine$double.xmax, Rel_SMAE.1),
         SMAE = ifelse(is.na(SMAE.1), .Machine$double.xmax, SMAE.1),
         runtime = ifelse(is.na(runtime.1), .Machine$double.xmax / 1e6, runtime.1 / 1e6),
         Max_Abs_Err = ifelse(is.na(Max_Abs_Err.1), .Machine$double.xmax, Max_Abs_Err.1),
         Proportion_Error = ifelse(is.na(Proportion_Error.1), .Machine$double.xmax, Proportion_Error.1),
         SD_Threshold = ifelse(is.na(SD_Threshold.1), .Machine$double.xmax, SD_Threshold.1),
         MAE_Derivative = ifelse(is.na(MAE_Derivative.1), .Machine$double.xmax, MAE_Derivative.1)) %>%
  select(-Rel_SMSE.1 : -MAE_Derivative.1) %>%
  mutate(Abs_Max_Success = ifelse(Max_Abs_Err < SD_Threshold * 3, 1, 0)) %>%
  select(-Max_Abs_Err, -SD_Threshold) %>%
  mutate(linear_solver = factor(linear_solver, levels = c("chol", "kf", "qr"),
                                labels = c("Cholesky", "KF", "QR")),
         k = factor(k, levels = 2:5,
                    labels = c("k = 2", "k = 3", "k = 4", "k = 5")))

# Keep successful jobs (proportion of correct estimation > 50%) only
res_success <- res_processed %>%
  filter(Proportion_Error > 0.5) %>% # filter out the cases where the error is too large
  select(-Abs_Max_Success, -Proportion_Error) 

# Figure 4: visualize accuracy vs problem size per k=2,3 across all design scales
fig4 <- res_success %>%
  filter(k == "k = 2" | k == "k = 3") %>%
  group_by(len, k, linear_solver) %>%
  summarise(Rel_SMSE_med = mean(Rel_SMSE),
            Rel_SMSE_low = mean(Rel_SMSE) - sd(Rel_SMSE) / sqrt(n()), 
            Rel_SMSE_high = mean(Rel_SMSE) + sd(Rel_SMSE) / sqrt(n())) %>%
  ggplot() + 
  geom_point(aes(x = len, y = Rel_SMSE_med, color = linear_solver)) +
  geom_errorbar(aes(x = len, ymin = Rel_SMSE_low, ymax = Rel_SMSE_high, color = linear_solver), width = 0.1) +
  scale_y_log10(labels = label_log(digits = 2)) + 
  scale_x_log10(labels = label_log(digits = 2),
                breaks = log_breaks(n = 5)) +
  facet_grid( ~ k, scale="free") +
  labs(y = "Relative SMSE", x="Problem size", color="Linear system solver") +
  scale_colour_manual(values = cbPalette[-1]) + 
  theme_bw() + 
  theme(legend.position = "bottom")
print(fig4)
ggsave(here::here("fig", "accuracy-k.pdf"), fig4, width = 10, height = 6)

# Figure 5: visualize runtime in seconds vs problem size per k=2,3 across all design scales
fig5 <- res_success %>%
  filter(k == "k = 2" | k == "k = 3") %>%
  group_by(len, k, linear_solver) %>%
  summarise(med_runtime = mean(runtime),
            runtime_low = mean(runtime) - 3 * sd(runtime) / sqrt(n()),
            runtime_high = mean(runtime) + 3 * sd(runtime) / sqrt(n()) 
            ) %>%
  ggplot() + 
  geom_point(aes(x = len, y = med_runtime, color = linear_solver)) +
  geom_errorbar(aes(x = len, ymin = runtime_low, ymax = runtime_high, color = linear_solver), width = 0.1) +
  scale_y_log10(labels = label_log(digits = 2)) + 
  scale_x_log10(labels = label_log(digits = 2),
                breaks = log_breaks(n = 5)) +
  facet_grid(~k, scales = "free") +
  labs(y = "Runtime in Seconds",x="Problem size", color="Linear system solver") + 
  scale_colour_manual(values = cbPalette[-1]) + 
  theme_bw() +
  theme(legend.position = "bottom")
print(fig5)
ggsave(here::here("fig", "runtime-k.pdf"), fig5, width = 10, height = 6)


############## summarize the number of success ##############
## Summarise # of success per instance
#res_processed %>%
#  group_by(len, k, design_scale, linear_solver) %>%
#  mutate(Success = (Proportion_Error > 0.5)) %>% 
#  summarise(Success = sum(Success) / n()) %>% # proportion of success across 30 replicates
#  ggplot() +
#  geom_point(aes(x = len, y = Success, color = linear_solver, shape=linear_solver)) +
#  facet_grid(design_scale~k, scales = "free") +
#  scale_x_continuous(
#    trans = "log10",                 
#    breaks = 10^(1:5),
#    labels = label_log(digits = 2)
#  ) +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  labs(y="Proportion of Success over All Replicates", x="Problem size", 
#       color = "Linear system solver", 
#       shape = "Linear system solver") +
#  theme_bw() +
#  theme(legend.position="bottom")
#
## per k
#res_processed %>%
#  group_by(len, k, linear_solver) %>%
#  mutate(Success = (Proportion_Error > 0.5)) %>% 
#  summarise(Success = sum(Success) / n()) %>% # proportion of success across 30 replicates
#  ggplot() +
#  geom_point(aes(x = len, y = Success, color = linear_solver, shape=linear_solver)) +
#  facet_grid(~ k, scales = "free") +
#  scale_x_continuous(
#    trans = "log10",                 
#    breaks = 10^(1:5),
#    labels = label_log(digits = 2)
#  ) +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  labs(y="Proportion of Success over All Replicates", x="Problem size", 
#       color = "Linear system solver", 
#       shape = "Linear system solver") +
#  theme_bw() +
#  theme(legend.position="bottom")
#
## per design scale
#res_processed %>%
#  group_by(len, design_scale, linear_solver) %>%
#  mutate(Success = (Proportion_Error > 0.5)) %>% 
#  summarise(Success = sum(Success) / n()) %>% # proportion of success over 30 replicates
#  ggplot() +
#  geom_point(aes(x = len, y = Success, color = linear_solver, shape=linear_solver)) +
#  facet_wrap(~design_scale, scales = "free") +
#  scale_x_continuous(
#    trans = "log10",                 
#    breaks = 10^(1:5),
#    labels = label_log(digits = 2)
#  ) +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  labs(y="Proportion of Success over All Replicates", x="Problem size", 
#       color = "Linear system solver", 
#       shape = "Linear system solver") +
#  theme_bw() +
#  theme(legend.position="bottom")
#
############### summarize accuracy vs problem size ##############
## Relative SMSE vs n for all k
#res_success %>%
#  group_by(len, k, design_scale, linear_solver) %>%
#  summarise(Rel_SMSE_med = median(Rel_SMSE),
#            Rel_SMSE_low = quantile(Rel_SMSE, 0.25),
#            Rel_SMSE_high = quantile(Rel_SMSE, 0.75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = Rel_SMSE_med, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = Rel_SMSE_low, ymax = Rel_SMSE_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_grid(design_scale ~ k, scale="free") +
#  labs(y = "Relative SMSE", x="Problem size", color="Linear system solver") +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() + 
#  theme(legend.position = "bottom")
#
## SMSE vs n for all k
#res_success %>%
#  group_by(len, k, design_scale, linear_solver) %>%
#  summarise(SMSE_med = median(SMSE),
#            SMSE_low = quantile(SMSE, 0.25),
#            SMSE_high = quantile(SMSE, 0.75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = SMSE_med, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = SMSE_low, ymax = SMSE_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_grid(design_scale ~ k, scale="free") +
#  labs(y = "SMSE", x="Problem size", color="Linear system solver") +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() + 
#  theme(legend.position = "bottom")
#
## Relative SMAE vs n for all k
#res_success %>%
#  group_by(len, k, design_scale, linear_solver) %>%
#  summarise(Rel_SMAE_med = median(Rel_SMAE),
#            Rel_SMAE_low = quantile(Rel_SMAE, 0.25),
#            Rel_SMAE_high = quantile(Rel_SMAE, 0.75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = Rel_SMAE_med, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = Rel_SMAE_low, ymax = Rel_SMAE_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_grid(design_scale ~ k, scale="free") +
#  labs(y = "Relative SMAE", x="Problem size", color="Linear system solver") +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() + 
#  theme(legend.position = "bottom")
#
## SMAE vs n for all k
#res_success %>%
#  group_by(len, k, design_scale, linear_solver) %>%
#  summarise(SMAE_med = median(SMAE),
#            SMAE_low = quantile(SMAE, 0.25),
#            SMAE_high = quantile(SMAE, 0.75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = SMAE_med, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = SMAE_low, ymax = SMAE_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_grid(design_scale ~ k, scale="free") +
#  labs(y = "SMAE", x="Problem size", color="Linear system solver") +
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() + 
#  theme(legend.position = "bottom")
#
############### visualize running time vs problem size ##############
## per k
#res_success %>%
#  group_by(len, k, linear_solver) %>%
#  summarise(med_runtime = median(runtime),
#            runtime_low = quantile(runtime, .25),
#            runtime_high = quantile(runtime, .75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = med_runtime, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = runtime_low, ymax = runtime_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_grid(~k, scales = "free") +
#  labs(y = "Runtime in Seconds",x="Problem size", color="Linear system solver") + 
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() +
#  theme(legend.position = "bottom")
#
## per design scale
#res_success %>%
#  group_by(len, design_scale, linear_solver) %>%
#  summarise(med_runtime = median(runtime),
#            runtime_low = quantile(runtime, .25),
#            runtime_high = quantile(runtime, .75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = med_runtime, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = runtime_low, ymax = runtime_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_wrap(~design_scale, scales = "free") +
#  labs(y = "Runtime in Seconds",x="Problem size", color="Linear system solver") + 
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() +
#  theme(legend.position = "bottom")
#
## design scale * k
#res_success %>%
#  group_by(len, k, design_scale, linear_solver) %>%
#  summarise(med_runtime = median(runtime),
#            runtime_low = quantile(runtime, .25),
#            runtime_high = quantile(runtime, .75)) %>%
#  ggplot() + 
#  geom_point(aes(x = len, y = med_runtime, color = linear_solver)) +
#  geom_errorbar(aes(x = len, ymin = runtime_low, ymax = runtime_high, color = linear_solver), width = 0.1) +
#  scale_y_log10(labels = label_log(digits = 2)) + 
#  scale_x_log10(labels = label_log(digits = 2),
#                breaks = log_breaks(n = 5)) +
#  facet_grid(k~design_scale, scales = "free") +
#  labs(y = "Runtime in Seconds",x="Problem size", color="Linear system solver") + 
#  scale_colour_manual(values = cbPalette[-1]) + 
#  theme_bw() +
#  theme(legend.position = "bottom")
