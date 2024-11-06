library(microbenchmark)
library(trendfilter)
library(Matrix)

# choose problem solvers -------------
algo_list <- list(
  algo_design = data.table(
    linear_solver = c("qr", "kf")
  )
)

# set up problem solvers -------------
problem_solver <- function(data, instance, linear_solver, ...) {
  y <- instance$y
  x <- instance$x
  w <- instance$w
  k <- instance$k
  mn <- instance$adj_mean
  rho <- instance$lambda
  linear_solver <- match.arg(linear_solver, c("qr", "kf"))

  Dkx <- dspline::d_mat(k, x, FALSE)
  tDkx <- t(as.matrix(Dkx))
  DtDkx <- Matrix::crossprod(Dkx)
  A <- diag(w) + rho * DtDkx
  b <- diag(w) %*% y + rho * tDkx %*% mn

  # Estimate Rt and save running times
  runtime <- switch(linear_solver,
    "qr" = microbenchmark::microbenchmark(
      {
        theta <- trendfilter:::linear_single_solve_test(1, y, w, x, rho, mn)
      },
      times = 3,
      unit = "us"
    ),
    "kf" = microbenchmark::microbenchmark(
      {
        theta <- trendfilter:::linear_single_solve_test(2, y, w, x, rho, mn)
      },
      times = 3,
      unit = "us"
    )
  )

  # Get averaged running times across 3 replicates
  mean_runtime <- as.list(summary(runtime))$mean[1]
  # Compute
  mse <- mean((A %*% theta - b)^2)
  mae <- mean(abs(A %*% theta - b))

  lst <- list()
  lst[["runtime"]] <- mean_runtime
  lst[["MSE"]] <- mse
  lst[["MAE"]] <- mae
  # lst[["theta"]] <- theta
  # lst[["A"]] <- A
  # lst[["b"]] <- b
  return(lst)
}
