algo_list <- list(
  algo_design = data.table(
    linear_solver = c("qr", "kf", "chol")
  )
)

linear_system_solver <- function(data, instance, linear_solver = c("qr", "kf", "chol"), tol = 1e-2, ...) {
  y <- instance$y
  x <- instance$x
  w <- instance$w
  mn <- instance$mn
  theta <- instance$theta
  rho <- instance$lambda

  linear_solver <- match.arg(linear_solver, c("qr", "kf", "chol"))
  solver_id <- switch(linear_solver, qr = 1L, kf = 2L, chol = 3L)

  # Estimate theta
  theta_est <- trendfilter:::linear_single_solve_test(solver_id, y, w, x, rho, mn)

  # Collect the runtime of the algorithm 
  mb <- microbenchmark::microbenchmark(
    invisible(trendfilter:::linear_single_solve_test(solver_id, y, w, x, rho, mn)), #avoids materializing returns
    times = 3L,
    unit = "us"
  )
  mean_runtime <- as.numeric(summary(mb)$mean[1])
  rm(mb)
  gc() # release memory
  
  ## Compute metrics
  diff <- theta_est - theta
  sq_err <- sum(diff * diff)
  abs_err <- abs(diff)
  sabs_err <- sum(abs_err)
  denom_sq <- sum(theta * theta)
  denom_abs <- sum(abs(theta))
  rel_smse <- sqrt(sq_err / denom_sq)
  smse <- sqrt(sq_err)
  rel_smae <- sqrt(sabs_err / denom_abs)
  smae <- sqrt(sabs_err)
  max_abs_err <- max(abs_err)
  sd_thred <- sd(theta)
  mae_deriv <- sum(abs(diff(theta) - diff(theta_est))) / length(theta)
  prop_err <- sum(abs_err < tol) / length(theta)

  #err <- sqrt(sum((theta_est - theta)^2)) / sqrt(length(theta))
  #rel_err <- sqrt(sum((theta_est - theta)^2)) / sqrt(sum(theta^2))
  #abserr <- sqrt(sum(abs(theta_est - theta)) / length(theta))

  ## Return results
  list(
    runtime = mean_runtime,
    Rel_SMSE = rel_smse,
    SMSE = smse,
    Rel_SMAE = rel_smae,
    SMAE = smae,
    Max_Abs_Err = max_abs_err,
    SD_Threshold = sd_thred,
    MAE_Derivative = mae_deriv,
    Proportion_Error = prop_err
  )
  #list(
  #  runtime = mean_runtime,
  #  RErr = rel_err,
  #  Err = err,
  #  AbsErr= abserr
  #)
}
