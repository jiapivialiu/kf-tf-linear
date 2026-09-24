# Generate manuscript Figure 2 from data/example-curves.rds.

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggforce)
library(cowplot)
library(scales)

example_dat <- readRDS(here::here("data", "example-curves.rds"))

solver_palette <- c(
  QR = "#009E73",
  KF = "#0072B2",
  Cholesky = "#D55E00"
)

qr_plot <- example_dat |>
  add_row(x = 5000) |>
  pivot_longer(QR) |>
  ggplot(aes(x)) +
  geom_line(aes(y = value, color = name), na.rm = TRUE) +
  geom_point(aes(y = truth), alpha = 0.2, shape = 20) +
  scale_colour_manual(values = solver_palette) +
  labs(y = "", x = "x", title = "QR") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_zoom(xlim = c(0, 500), ylim = c(-100, 100), horizontal = FALSE) +
  scale_y_continuous(
    trans = pseudo_log_trans(base = 10),
    breaks = c(-1e10, -1e5, -100, 0, 100, 1e10, 1e5),
    labels = label_log(digits = 2)
  )

kf_plot <- example_dat |>
  add_row(x = 5000) |>
  pivot_longer(KF) |>
  ggplot(aes(x)) +
  geom_point(aes(y = truth), alpha = 0.2, shape = 20) +
  geom_line(aes(y = value, color = name), na.rm = TRUE) +
  scale_colour_manual(values = solver_palette) +
  labs(y = "True signal / Estimate", x = "x", title = "Kalman Filter") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_zoom(xlim = c(0, 500), horizontal = FALSE) +
  scale_y_continuous(breaks = c(9, 10, 11))

cholesky_plot <- example_dat |>
  add_row(x = 5000) |>
  pivot_longer(Cholesky) |>
  ggplot(aes(x)) +
  geom_line(aes(y = value, color = name), na.rm = TRUE) +
  geom_point(aes(y = truth), alpha = 0.2, shape = 20) +
  scale_colour_manual(values = solver_palette) +
  labs(y = "", x = "x", title = "Cholesky") +
  theme_bw() +
  theme(legend.position = "none") +
  facet_zoom(xlim = c(0, 500), horizontal = FALSE) +
  scale_y_continuous(
    trans = pseudo_log_trans(),
    breaks = c(-100, -10, 0, 10, 100)
  )

figure2 <- plot_grid(kf_plot, qr_plot, cholesky_plot, nrow = 1)

ggsave(
  here::here("fig", "exp-example-djm.pdf"),
  figure2,
  width = 10,
  height = 6
)
