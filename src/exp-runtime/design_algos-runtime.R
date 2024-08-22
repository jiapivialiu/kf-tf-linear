# choose problem solvers -------------
algo_list <- list(
  algo_design = data.table::CJ(
    method = c("sparse_qr", "kf")
  )
)

# set up problem solvers -------------
problem_solver <- function(data, method, instance, ...) {
  y <- instance$y
  x <- instance$x
  w <- instance$w
  k <- instance$k
  lambda <- instance$lambda
  
  len <- length(y)
  
  # Estimate Rt and save running times
  runtime <- switch(method,
    "sparse_qr" = microbenchmark(
      {
        theta <- trendfilter::trendfilter(
          y = y, x = x, weights = w, k = k, lambda = lambda, 
          control = trendfilter_control_list(
            admm_control = admm_control_list(k = k, linear_solver = 1L)))
      },
      times = 10,
      unit = "us"
    ),
    "kf" = microbenchmark(
      {
        theta <- trendfilter::trendfilter(
          y = y, x = x, weights = w, k = k, lambda = lambda)
      },
      times = 10,
      unit = "us"
    )
  )
  
  # Save running times and Rt accuracy
  mean_runtime <- as.list(summary(runtime))$mean[1]
  
  lst <- list()
  lst[["runtime"]] <- mean_runtime
  return(lst)
}

