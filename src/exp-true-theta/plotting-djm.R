library(purrr)
library(forcats)
library(dplyr)
library(tidyr)
library(data.table)
library(ggplot2)
library(cowplot)
library(scales)

cbPalette <- c(
  # "#999999",
  # Cholesky = "#E69F00",
  # KF = "#56B4E9",
  QR = "#009E73",
  # "#F0E442",
  KF = "#0072B2",
  Cholesky = "#D55E00" #,
  # "#CC79A7"
)

path <- here::here("src", "exp-true-theta")
data_generator_path <- file.path(path, "generate_data.R")
design_solver_path <- file.path(path, "design_solver.R")
source(data_generator_path)
source(design_solver_path)

############## Demonstrate the problematic behavior in an example ##############
if (file.exists(here::here("data", "example-curves.rds"))) {
  example_dat <- readRDS(here::here("data", "example-curves.rds"))
} else {
  len <- 10000L
  k <- 5L
  design_scale <- 0.6

  remotes::install_github("jiapivialiu/trendfilter")
  seed <- 336
  dat <- data_generator(
    len = len,
    k = k,
    design_scale = design_scale,
    lambda = 1,
    seed = seed
  )
  quadrat_solver <- function(solver) {
    stopifnot(solver %in% 1:3)
    with(
      dat,
      trendfilter:::linear_single_solve_test(solver, y, w, x, lambda, mn)
    )
  }

  theta_qr <- quadrat_solver(1)
  theta_kf <- quadrat_solver(2)
  theta_chol <- quadrat_solver(3)

  example_dat <- data.table(
    x = dat$x,
    truth = dat$theta,
    KF = theta_kf,
    Cholesky = theta_chol,
    QR = theta_qr
  )
  saveRDS(example_dat, here::here("data", "example-curves.rds"))
}

qr_plt <- example_dat |>
  add_row(x = 5000) |>
  pivot_longer(QR) |>
  ggplot(aes(x)) +
  geom_line(aes(y = value, col = name), na.rm = TRUE) +
  geom_point(aes(y = truth), alpha = 0.2, shape = 20) +
  scale_colour_manual(values = cbPalette) +
  labs(y = "", x = "x", title = "QR") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_zoom(xlim = c(0, 500), ylim = c(-100, 100), horizontal = FALSE) +
  scale_y_continuous(
    trans = pseudo_log_trans(base = 10),
    breaks = c(-1e10, -1e5, -100, 0, 100, 1e10, 1e5),
    labels = label_log(digits = 2)
  )

kf_plt <- example_dat |>
  add_row(x = 5000) |>
  pivot_longer(KF) |>
  ggplot(aes(x)) +
  geom_point(aes(y = truth), alpha = 0.2, shape = 20) +
  geom_line(aes(y = value, col = name), na.rm = TRUE) +
  scale_colour_manual(values = cbPalette) +
  labs(y = "True signal / Estimate)", x = "x", title = "Kalman Filter") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_zoom(xlim = c(0, 500), horizontal = FALSE) +
  scale_y_continuous(breaks = c(9, 10, 11))

chol_plt <- example_dat |>
  add_row(x = 5000) |>
  pivot_longer(Cholesky) |>
  ggplot(aes(x)) +
  geom_line(aes(y = value, col = name), na.rm = TRUE) +
  geom_point(aes(y = truth), alpha = 0.2, shape = 20) +
  scale_colour_manual(values = cbPalette) +
  labs(y = "", x = "x", title = "Cholesky") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_zoom(xlim = c(0, 500), horizontal = FALSE) +
  scale_y_continuous(
    trans = pseudo_log_trans(),
    breaks = c(-100, -10, 0, 10, 100),
  )

fig3 <- plot_grid(kf_plt, qr_plt, chol_plt, nrow = 1)
print(fig3)
# save as pdf
ggsave(here::here("fig", "exp-example-djm.pdf"), fig3, width = 10, height = 6)

# Compute the `kappa` value
#Dkx <- dspline::d_mat(k, dat$x, FALSE)
#DtDkx <- Matrix::crossprod(Dkx)
#w <- rep(1/len, len)
#A <- diag(w) + 1 * DtDkx
#kappa(A) # time-consuming

############## Display the experimental results ##############
# Read the experimental results
results <- readRDS(here::here("data/results.rds"))


# Figure 4: visualize accuracy vs problem size per k=2,3 across all design scales
fig4 <- results %>%
  mutate(
    linear_solver = factor(
      linear_solver,
      levels = c("chol", "kf", "qr"),
      labels = c("Cholesky", "KF", "QR")
    ),
    k = factor(k, levels = 2:5, labels = c("k = 2", "k = 3", "k = 4", "k = 5"))
  ) |>
  filter(k == "k = 2" | k == "k = 3") %>%
  mutate(linear_solver = fct_relevel(linear_solver, "KF", "QR")) |>
  group_by(len, k, linear_solver) %>%
  summarise(
    MAE = median(SMAE.1^2, na.rm = TRUE) / len[1],
    MAE_low = quantile(SMAE.1^2, .75, na.rm = TRUE) / len[1],
    MAE_high = quantile(SMAE.1^2, .25, na.rm = TRUE) / len[1]
  ) %>%
  ggplot() +
  geom_point(aes(x = len, y = MAE, color = linear_solver), shape = 20) +
  geom_errorbar(
    aes(x = len, ymin = MAE_low, ymax = MAE_high, color = linear_solver),
    width = 0.05
  ) +
  scale_y_log10(labels = label_log(digits = 2)) +
  scale_x_log10(labels = label_log(digits = 2), breaks = c(1e3, 1e4, 1e5)) +
  facet_grid(~k, scales = "free_x") +
  labs(y = "Mean absolute error", x = "# of observations", color = "") +
  scale_colour_manual(values = cbPalette) +
  theme_bw() +
  theme(legend.position = "bottom", legend.key.width = unit(3, "picas"))
print(fig4)
ggsave(here::here("fig", "accuracy-k.pdf"), fig4, width = 7, height = 4)

# Figure 5: visualize runtime in seconds vs problem size per k=2,3 across all design scales
fig5 <- results %>%
  mutate(
    linear_solver = factor(
      linear_solver,
      levels = c("chol", "kf", "qr"),
      labels = c("Cholesky", "KF", "QR")
    ),
    k = factor(k, levels = 2:5, labels = c("k = 2", "k = 3", "k = 4", "k = 5"))
  ) |>
  mutate(linear_solver = fct_relevel(linear_solver, "KF", "QR")) |>
  filter(k == "k = 2" | k == "k = 3") %>%
  group_by(len, k, linear_solver) %>%
  summarise(
    med_runtime = median(runtime.1 / 1e6),
    runtime_low = quantile(runtime.1 / 1e6, .95),
    runtime_high = quantile(runtime.1 / 1e6, .05)
  ) %>%
  ggplot() +
  geom_point(aes(x = len, y = med_runtime, color = linear_solver), shape = 20) +
  geom_errorbar(
    aes(
      x = len,
      ymin = runtime_low,
      ymax = runtime_high,
      color = linear_solver
    ),
    width = 0.05
  ) +
  scale_y_log10(labels = label_log(digits = 2)) +
  scale_x_log10(
    labels = label_log(digits = 2),
    breaks = c(1e3, 1e4, 1e5, 1e6)
  ) +
  facet_grid(~k, scales = "free") +
  labs(y = "Runtime (seconds)", x = "# of observations", color = "") +
  scale_colour_manual(values = cbPalette) +
  theme_bw() +
  theme(legend.position = "bottom", legend.key.width = unit(3, "picas"))
print(fig5)
ggsave(here::here("fig", "runtime-k.pdf"), fig5, width = 7, height = 4)
