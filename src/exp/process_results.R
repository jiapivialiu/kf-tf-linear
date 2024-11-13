# results.R
library(ggplot2)
library(RColorBrewer)

process_results <- function(save_to_here = here::here("results.RDS")) {
  # Join job parameters and results
  res <- ijoin(
    getJobPars(ids = findDone()),
    reduceResultsDataTable(ids = findDone(), fun = function(x) list(res_list = x))
  )
  if (!is.data.frame(res)) {
    res <- as.data.frame(res)
  }

  # Extract relevant metrics from results
  for (i in 1:nrow(res)) {
    res$runtime[[i]] <- res$result[[i]]$res_list$runtime
    res$MSE[[i]] <- res$result[[i]]$res_list$MSE
    res$MAE[[i]] <- res$result[[i]]$res_list$MAE
    res$rho[[i]] <- res$result[[i]]$res_list$rho
  }
  res <- res[, -"result"] # drop the nested results

  # Unwrap the parameters
  for (i in 1:nrow(res)) {
    res$k[[i]] <- res$prob.pars[[i]]$k
    res$len[[i]] <- res$prob.pars[[i]]$len
    res$linear_solver[[i]] <- res$algo.pars[[i]]$linear_solver
    res$rho_scale[[i]] <- res$prob.pars[[i]]$lambda_max_scale
  }
  res <- res[, -"prob.pars"] # drop the nested results
  res <- res[, -"algo.pars"] # drop the nested results

  # modify labels
  res <- res %>%
    mutate(k = case_when(
      k == 2 ~ "k=2",
      k == 3 ~ "k=3",
      k == 4 ~ "k=4",
      TRUE ~ as.character(k) # Keep other values as they are
    )) %>%
    mutate(linear_solver = case_when(
      linear_solver == "qr" ~ "Sparse QR",
      linear_solver == "kf" ~ "KF",
      TRUE ~ linear_solver # Keep other values unchanged
    ))

  saveRDS(res, save_to_here)

  return(res)
}

visualize_runtime <- function(res, group_by_k = FALSE,
                              filter_rho = "small", scale_y_log10 = TRUE,
                              scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)

  if (group_by_k) {
    fig <- res %>%
      group_by(len, linear_solver, k) %>%
      summarise(runtime = mean(runtime)) %>%
      ggplot(aes(x = len, y = runtime)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      group_by(len, linear_solver) %>%
      summarise(runtime = mean(runtime)) %>%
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

visualize_rho <- function(res, group_by_k = FALSE,
                          filter_rho = "small", scale_y_log10 = TRUE,
                          scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)

  if (group_by_k) {
    fig <- res %>%
      group_by(len, linear_solver, k) %>%
      summarise(rho = mean(rho)) %>%
      ggplot(aes(x = len, y = rho)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged runtimes", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      group_by(len, linear_solver) %>%
      summarise(rho = mean(rho)) %>%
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

visualize_mse <- function(res, group_by_k = FALSE, filter_rho = "small", 
                          scale_y_log10 = TRUE, scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)

  if (group_by_k) {
    fig <- res %>%
      group_by(len, linear_solver, k) %>%
      summarise(mse = mean(MSE)) %>%
      ggplot(aes(x = len, y = mse)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged MSE", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      group_by(len, linear_solver) %>%
      summarise(mse = mean(MSE)) %>%
      ggplot(aes(x = len, y = mse)) +
      geom_point(aes(col = linear_solver)) +
      scale_color_manual(values = brewer.pal(3, "Set2")) +
      labs(y = "Averaged MSE", x = "Signal lengths") +
      theme_bw() +
      theme(legend.position = "bottom")
  }
  if (scale_y_log10) fig <- fig + scale_y_log10()
  if (scale_x_log10) fig <- fig + scale_x_log10()
  print(fig)
}

visualize_mae <- function(res, group_by_k = FALSE, filter_rho = "large", 
                          scale_y_log10 = TRUE, scale_x_log10 = TRUE) {
  filter_rho <- match.arg(filter_rho, c("small", "middle", "large", "all"))
  if (filter_rho == "small") {
    res <- res %>% filter(rho_scale == .00001)
  } else if (filter_rho == "middle") {
    res <- res %>% filter(rho_scale == .0001)
  } else if (filter_rho == "large") res <- res %>% filter(rho_scale == .001)

  if (group_by_k) {
    fig <- res %>%
      group_by(len, linear_solver, k) %>%
      summarise(mae = mean(MAE)) %>%
      ggplot(aes(x = len, y = mae)) +
      geom_point(aes(col = linear_solver)) +
      facet_wrap(~k, scales = "free_y") +
      labs(y = "Averaged MSEs", x = "Signal lengths") +
      scale_color_manual(values = brewer.pal(3, "Set1")) +
      theme_bw() +
      theme(legend.position = "bottom")
  } else {
    fig <- res %>%
      group_by(len, linear_solver) %>%
      summarise(mae = mean(MAE)) %>%
      ggplot(aes(x = len, y = mae)) +
      geom_point(aes(col = linear_solver)) +
      scale_color_manual(values = brewer.pal(3, "Set2")) +
      labs(y = "Averaged MAEs", x = "Signal lengths") +
      theme_bw() +
      theme(legend.position = "bottom")
  }
  if (scale_y_log10) fig <- fig + scale_y_log10()
  if (scale_x_log10) fig <- fig + scale_x_log10()
  print(fig)
}
