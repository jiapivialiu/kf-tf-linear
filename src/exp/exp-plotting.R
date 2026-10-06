# Generate manuscript Figures 3, 4, and 7 from data/results.rds.
# outputs are written to fig/.

library(dplyr)
library(forcats)
library(ggplot2)
library(scales)

results <- readRDS(here::here("data/results.rds"))

solver_palette <- c(
  QR = "#009E73",
  KF = "#0072B2",
  Cholesky = "#D55E00"
)

# Shared labels used by Figures 3 and 4.
results_main <- results %>%
  mutate(
    linear_solver = factor(
      linear_solver,
      levels = c("chol", "kf", "qr"),
      labels = c("Cholesky", "KF", "QR")
    ),
    linear_solver = fct_relevel(linear_solver, "KF", "QR"),
    k = factor(k, levels = 2:5, labels = paste("k =", 2:5))
  )

# Figure 3: estimation accuracy.
figure3_data <- results_main %>%
  filter(k %in% c("k = 2", "k = 3")) %>%
  mutate(
    log_MAE_instance = ifelse(
      SMAE.1 > 0,
      log(SMAE.1^2 / len),
      NA_real_
    )
  ) %>%
  group_by(len, k, linear_solver) %>%
  summarise(
    MAE = median(SMAE.1^2, na.rm = TRUE) / len[1],
    MAE_low = quantile(SMAE.1^2, 0.25, na.rm = TRUE) / len[1],
    MAE_high = quantile(SMAE.1^2, 0.75, na.rm = TRUE) / len[1],
    MAE_log_se = sd(log_MAE_instance, na.rm = TRUE) /
      sqrt(sum(is.finite(log_MAE_instance))),
    MAE_std_low = exp(log(MAE) - MAE_log_se),
    MAE_std_high = exp(log(MAE) + MAE_log_se)
  )

figure3_base <- figure3_data %>%
  ggplot() +
  geom_point(aes(x = len, y = MAE, color = linear_solver), shape = 20) +
  scale_y_log10(labels = label_log(digits = 2)) +
  scale_x_log10(labels = label_log(digits = 2), breaks = c(1e3, 1e4, 1e5)) +
  facet_grid(~k, scales = "free_x") +
  labs(y = "Mean absolute error", x = "# of observations", color = "") +
  scale_colour_manual(values = solver_palette) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.key.width = grid::unit(3, "picas")
  )

figure3 <- figure3_base +
  geom_errorbar(
    aes(x = len, ymin = MAE_low, ymax = MAE_high, color = linear_solver),
    width = 0.05
  )

ggsave(here::here("fig/accuracy-k.pdf"), figure3, width = 7, height = 4)

figure3_std <- figure3_base +
  geom_errorbar(
    aes(x = len, ymin = MAE_std_low, ymax = MAE_std_high,
        color = linear_solver),
    width = 0.05
  )

ggsave(here::here("fig/accuracy-k-std.pdf"), figure3_std,
       width = 7, height = 4)

# Figure 4: runtime.
figure4_data <- results_main %>%
  filter(k %in% c("k = 2", "k = 3")) %>%
  mutate(
    log_runtime = ifelse(
      runtime.1 > 0,
      log(runtime.1 / 1e6),
      NA_real_
    )
  ) %>%
  group_by(len, k, linear_solver) %>%
  summarise(
    med_runtime = median(runtime.1 / 1e6),
    runtime_low = quantile(runtime.1 / 1e6, 0.05),
    runtime_high = quantile(runtime.1 / 1e6, 0.95),
    runtime_log_se = sd(log_runtime, na.rm = TRUE) /
      sqrt(sum(is.finite(log_runtime))),
    runtime_std_low = exp(log(med_runtime) - 3 * runtime_log_se),
    runtime_std_high = exp(log(med_runtime) + 3 * runtime_log_se)
  )

figure4_base <- figure4_data %>%
  ggplot() +
  geom_point(
    aes(x = len, y = med_runtime, color = linear_solver),
    shape = 20
  ) +
  scale_y_log10(labels = label_log(digits = 2)) +
  scale_x_log10(
    labels = label_log(digits = 2),
    breaks = c(1e3, 1e4, 1e5, 1e6)
  ) +
  facet_grid(~k, scales = "free") +
  labs(y = "Runtime (seconds)", x = "# of observations", color = "") +
  scale_colour_manual(values = solver_palette) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.key.width = grid::unit(3, "picas")
  )

figure4 <- figure4_base +
  geom_errorbar(
    aes(
      x = len,
      ymin = runtime_low,
      ymax = runtime_high,
      color = linear_solver
    ),
    width = 0.05
  )

ggsave(here::here("fig/runtime-k.pdf"), figure4, width = 7, height = 4)

figure4_std <- figure4_base +
  geom_errorbar(
    aes(
      x = len,
      ymin = runtime_std_low,
      ymax = runtime_std_high,
      color = linear_solver
    ),
    width = 0.05
  )

ggsave(here::here("fig/runtime-k-std.pdf"), figure4_std,
       width = 7, height = 4)

# Figure 7: proportion of correct estimation.
figure7_data <- results %>%
  filter(!is.na(Rel_SMSE.1)) %>%
  mutate(
    linear_solver = factor(
      linear_solver,
      levels = c("chol", "kf", "qr"),
      labels = c("Cholesky", "KF", "QR")
    ),
    k = factor(k, levels = 2:5, labels = paste("k =", 2:5)),
    Success = Proportion_Error.1 > 0.5
  ) %>%
  group_by(len, k, design_scale, linear_solver) %>%
  summarise(Success = sum(Success) / n(), .groups = "drop")

figure7 <- figure7_data %>%
  ggplot() +
  geom_point(
    aes(
      x = len,
      y = Success,
      color = linear_solver,
      shape = linear_solver
    )
  ) +
  facet_grid(design_scale ~ k, scales = "free") +
  scale_x_continuous(
    trans = "log10",
    breaks = 10^(1:5),
    labels = label_log(digits = 2)
  ) +
  scale_colour_manual(values = c("#E69F00", "#56B4E9", "#009E73")) +
  labs(
    y = "Proportion of Success",
    x = "Problem size",
    color = "Linear system solver",
    shape = "Linear system solver"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave(here::here("fig/prop_success.pdf"), figure7, width = 8.5, height = 8)
