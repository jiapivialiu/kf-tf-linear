library(dplyr)
library(tidyr)
library(ggplot2)
library(magrittr)

visualize_runtime_manual <- function(res, group_by_k = FALSE,
                                     filter_rho = "all", 
                                     scale_y_log10 = TRUE,
                                     scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)
  
  if (group_by_k) {
    fig <- res %>%
      pivot_longer(cols = kf_runtime:qr_runtime, names_to = "linear_solver", 
                   values_to = "runtime") %>% 
      group_by(len, linear_solver, k) %>%
      ggplot(aes(x = len, y = runtime)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      pivot_longer(cols = kf_runtime:qr_runtime, names_to = "linear_solver", 
                   values_to = "runtime") %>% 
      group_by(len, linear_solver) %>%
      ggplot(aes(x = len, y = runtime)) +
      geom_point(aes(col = linear_solver)) +
      scale_color_manual(values = brewer.pal(3, "Set2")) +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      theme_bw() +
      theme(legend.position = "bottom")
  }
  if (scale_y_log10) fig <- fig + scale_y_log10()
  if (scale_x_log10) fig <- fig + scale_x_log10()
  print(fig)
}

visualize_mse_manual <- function(res, group_by_k = FALSE,
                                     filter_rho = "all", 
                                     scale_y_log10 = TRUE,
                                     scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)
  
  if (group_by_k) {
    fig <- res %>%
      pivot_longer(cols = kf_mse:qr_mse, names_to = "linear_solver", 
                   values_to = "mse") %>% 
      group_by(len, linear_solver, k) %>%
      ggplot(aes(x = len, y = mse)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      pivot_longer(cols = kf_mse:qr_mse, names_to = "linear_solver", 
                   values_to = "mse") %>% 
      group_by(len, linear_solver) %>%
      ggplot(aes(x = len, y = mse)) +
      geom_point(aes(col = linear_solver)) +
      scale_color_manual(values = brewer.pal(3, "Set2")) +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      theme_bw() +
      theme(legend.position = "bottom")
  }
  if (scale_y_log10) fig <- fig + scale_y_log10()
  if (scale_x_log10) fig <- fig + scale_x_log10()
  print(fig)
}

visualize_mae_manual <- function(res, group_by_k = FALSE,
                                 filter_rho = "all", 
                                 scale_y_log10 = TRUE,
                                 scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)
  
  if (group_by_k) {
    fig <- res %>%
      pivot_longer(cols = kf_mae:qr_mae, names_to = "linear_solver", 
                   values_to = "mae") %>% 
      group_by(len, linear_solver, k) %>%
      ggplot(aes(x = len, y = mae)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      pivot_longer(cols = kf_mae:qr_mae, names_to = "linear_solver", 
                   values_to = "mae") %>% 
      group_by(len, linear_solver) %>%
      ggplot(aes(x = len, y = mae)) +
      geom_point(aes(col = linear_solver)) +
      scale_color_manual(values = brewer.pal(3, "Set2")) +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      theme_bw() +
      theme(legend.position = "bottom")
  }
  if (scale_y_log10) fig <- fig + scale_y_log10()
  if (scale_x_log10) fig <- fig + scale_x_log10()
  print(fig)
}


visualize_rho_manual <- function(res, group_by_k = FALSE,
                                 filter_rho = "all", 
                                 scale_y_log10 = TRUE,
                                 scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)
  
  if (group_by_k) {
    fig <- res %>%
      pivot_longer(cols = kf_rho:qr_rho, names_to = "linear_solver", 
                   values_to = "rho") %>% 
      group_by(len, linear_solver, k) %>%
      ggplot(aes(x = len, y = rho)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      pivot_longer(cols = kf_rho:qr_rho, names_to = "linear_solver", 
                   values_to = "rho") %>% 
      group_by(len, linear_solver) %>%
      ggplot(aes(x = len, y = rho)) +
      geom_point(aes(col = linear_solver)) +
      scale_color_manual(values = brewer.pal(3, "Set2")) +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      theme_bw() +
      theme(legend.position = "bottom")
  }
  if (scale_y_log10) fig <- fig + scale_y_log10()
  if (scale_x_log10) fig <- fig + scale_x_log10()
  print(fig)
}

