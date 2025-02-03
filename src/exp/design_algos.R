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
<<<<<<< HEAD
problem_solver <- function(data, instance, linear_solver, ...) {
=======
linear_system_solver <- function(data, instance, linear_solver, ...) {
>>>>>>> bc50cd7 (update manuscript a bit)
  y <- instance$y
  x <- instance$x
  w <- instance$w
  k <- instance$k
  mn <- instance$adj_mean
  rho <- instance$lambda
<<<<<<< HEAD
  linear_solver <- match.arg(linear_solver, c("qr", "kf"))

=======
  rho_scale <- instance$lambda_max_scale
  linear_solver <- match.arg(linear_solver, c("qr", "kf"))

  x <- (x - min(x)) / diff(range(x)) * length(x) # scale x to increase numeric stability

  # Estimate Rt and save running times
  if (linear_solver == "qr") {
    theta <- trendfilter:::linear_single_solve_test(1, y, w, x, rho, mn)
    runtime <- microbenchmark::microbenchmark(
      {
        trendfilter:::linear_single_solve_test(1, y, w, x, rho, mn)
      },
      times = 10,
      unit = "us"
    )
  } else if (linear_solver == "kf") {
    theta <- trendfilter:::linear_single_solve_test(2, y, w, x, rho, mn)
    runtime <- microbenchmark::microbenchmark(
      {
        trendfilter:::linear_single_solve_test(2, y, w, x, rho, mn)
      },
      times = 10,
      unit = "us"
    )
  } else {
    cli::cli_abort("Linear solver must be `qr` or `kf`.")
  }

>>>>>>> bc50cd7 (update manuscript a bit)
  Dkx <- dspline::d_mat(k, x, FALSE)
  tDkx <- t(as.matrix(Dkx))
  DtDkx <- Matrix::crossprod(Dkx)
  A <- diag(w) + rho * DtDkx
  b <- diag(w) %*% y + rho * tDkx %*% mn

<<<<<<< HEAD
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
  lst[["rho"]] <- rho
=======
  # Get averaged running times across 3 replicates
  mean_runtime <- as.list(summary(runtime))$mean[1]

  # Compute
  squared_res <- (A %*% theta - b)^2
  abs_res <- abs(A %*% theta - b)
  mse <- sum(squared_res) / length(b)
  mae <- sum(abs_res) / length(b)
  rrn <- sum(squared_res) / sum(abs(b)) # relative residual norm

  lst <- list()
  lst[["theta"]] <- theta
  lst[["runtime"]] <- mean_runtime
  lst[["MSE"]] <- mse
  lst[["MAE"]] <- mae
  lst[["RRN"]] <- rrn
  lst[["rho"]] <- rho
  lst[["rho_scale"]] <- rho_scale
  lst[["min_x_diff"]] <- min(diff(x))
  lst[["max_x_diff"]] <- max(diff(x))
>>>>>>> bc50cd7 (update manuscript a bit)
  return(lst)
}
