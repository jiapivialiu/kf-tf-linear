## create problems -------------
prob_list <- list(
<<<<<<< HEAD
  prob_design_pilot = data.table::CJ(
    len = floor(exp(seq(log(1e2L), log(1e4L), length = 10))), 
    k = 2:4,
    lambda_max_scale = c(.00001, .0001, .001)
=======
  prob_design_short = data.table::CJ(
    len = floor(exp(seq(log(1e2L), log(1e5L), length = 50)))[1:33], # signal length
    k = 1:4, # curvature degree
    design_scale = c(0, 1, 3, 7), # 0: even space; uneven-space level: 1 day, half a week, a week)
    signal_shape = "sine"
  ),
  prob_design_long = data.table::CJ(
    len = floor(exp(seq(log(1e2L), log(1e5L), length = 50)))[34:50],
    k = 1:4,
    design_scale = c(0, 1, 3, 7),
    signal_shape = "sine"
>>>>>>> bc50cd7 (update manuscript a bit)
  )
)

## generate data -----------------------
<<<<<<< HEAD
data_generator <- function(
    data = NULL, job, len = 10L, k = 4L, lambda_max_scale = .001, equal_design = TRUE, even_weights = TRUE, 
    zero_adj_mean = TRUE, signal_shape = "sine", noise_scale = 0.2, ...) {
  if (!is.integer(len)) {
    len <- floor(len)
  }
  # input random seeds?

  signal_shape <- match.arg(signal_shape, c("v_shape", "sine"))

  # Generate uneven signal locations
  x_equal <- switch(signal_shape,
    "sine" = 1:len / (len + 1) * 2 * pi,
    "v_shape" = 1:len,
    stop("Invalid shape option")
  )
  if (equal_design) x_noise <- 0 else x_noise <- runif(len, min = -0.2, max = 0.2) # Add some random noises
  x <- sort(x_equal + x_noise)
  # scale x
  x <- (x - min(x)) / diff(range(x)) * len
  # handling repeated data locations
  i <- 0
  while (any(diff(x) == 0)) {
    i <- i + 1
    cli::cli_warn("Signal locations must be unique.")
    logic_index <- which(c(diff(x) == 0, FALSE))
    x0 <- c(0, x)
    x[logic_index] <- (x0[logic_index] + x0[logic_index + 1]) / 2
    x <- sort(x)
    if (i > 5) {
      break
    }
  }

  # Generate uneven signal weights
  if (even_weights) {
    w <- rep(1, len)
  } else {
    w0 <- rpois(len, 5)
    w <- w0 / sum(w0) * len
=======
#' Generate synthetic data based on specified parameters
#'
#' This function generates synthetic data for testing and experimentation purposes.
#'
#' @param data Optional. Existing data to be used. Default is NULL.
#' @param job Job identifier for the data generation task.
#' @param len Integer. Length of the data to be generated. Default is 10.
#' @param k Integer. Number of clusters or groups. Default is 4.
#' @param lambda_max_scale Numeric (> 0). Scaling factor for the maximum lambda value. Default is 1e-4.
#' @param design_scale Numeric. Scale of the noise of signal locations. When `design_scale == 0`, signals are evenly spaced. Default is 0.2, i.e., 20%.
#' @param design_tol Numeric (> 0). tolerance of closest data location. Default is 1e-4.
#' @param even_weights Logical. If TRUE, weights will be even. Default is TRUE.
#' @param zero_adj_mean Logical. If TRUE, the mean will be adjusted to zero. Default is TRUE.
#' @param signal_shape Character. Shape of the signal, either "sine" or "adj_sine". Default is "sine".
#' @param noise_scale Numeric (any real value). Scale of the noise of signals. Default is 0.2.
#' @param ...
#'
#' @return A list containing the generated data and problem designs.
#' #'
#' @examples
#' data_generator()
data_generator <- function(
    data = NULL, job, len = 10L, k = 4L, lambda_max_scale = 1e-4,
    design_scale = .2, design_tol = 1e-4, weight_tol = 1e-4,
    even_weights = TRUE, zero_adj_mean = TRUE,
    signal_shape = "sine", noise_scale = .2, lambda = NULL, ...) {
  if (!is.integer(len)) {
    len <- floor(len)
  }
  signal_shape <- match.arg(signal_shape, c("sine", "v-shape"))

  ##### Data locations #####
  x_equal <- 1:len
  # Generate uneven signal locations
  if (design_scale != 0) {
    design_scale <- abs(design_scale)
    # if (design_scale > len) design_scale <- len #? the largest scale for uneven locations
    x_noise <- runif(len, min = -design_scale, max = design_scale)
  } else {
    x_noise <- 0
  }
  x <- sort(x_equal + x_noise)

  # Handle negative locations with tolerance
  design_tol <- abs(design_tol)
  if (any(x < design_tol)) {
    x <- x - min(x) + design_tol
    cli::cli_warn("Negative data locations adjusted.")
  }

  # Handling repeated locations with tolerance
  t <- 0 # attempt time counter
  while (any(diff(x) < design_tol)) {
    cli::cli_warn("Signal locations must be distinct no smaller than the tolerance `design_tol` distance.")
    t <- t + 1
    if (t > 5) {
      cli::cli_abort("Attempt time limit exceeded. Re-generate new data.")
    }

    logic_index <- which(diff(x) < design_tol)
    i <- 1
    while (i < length(x)) {
      if (x[i + 1] - x[i] < design_tol) {
        x[i] <- (x[i] + x[i + 1]) / 2
        x <- c(x[1:i], x[(i + 2):length(x)])
      } else {
        i <- i + 1
      }
    }
    len <- length(x)
  }

  # Generate signal weights
  if (even_weights) {
    w <- rep(1, len)
  } else {
    w <- rpois(len, 5)
    # w <- w / sum(w) * len
  }
  w <- w / sum(w)
  while (any(w < weight_tol)) {
    idw <- which(w > weight_tol)
    w <- w[idw]
    x <- x[idw]
    len <- length(x)
>>>>>>> bc50cd7 (update manuscript a bit)
  }

  # Generate Sine curves with random noises
  # Use switch to select the desired signal shape
  y0 <- switch(signal_shape,
<<<<<<< HEAD
    "sine" = sin(x),
    "v_shape" = c((len / 2):1, 1:(len / 2)) + 1,
    stop("Invalid shape option")
  ) # Error handling for invalid option
  # Add noises to signals
  y <- y0 + noise_scale * rnorm(len)

=======
    "sine" = sin(x / (2 * pi * len / 100)),
    "v-shape" = c((floor(len / 2) + 1):2, 2:(len - floor(len / 2) + 1)),
    stop("Invalid shape option") # Error handling for invalid option
  )
  # Add noises to signals
  y <- y0 + noise_scale * rnorm(len)

  # scale sine signal locations for visualization
  x <- x / (len + 1) * 4 * pi * len / 100 # 2 periods

>>>>>>> bc50cd7 (update manuscript a bit)
  # Generate random mean adjustments
  if (zero_adj_mean) adj_mean <- numeric(len - k) else adj_mean <- rnorm(len - k)

  # choose a medium-size lambda
<<<<<<< HEAD
  lambda <- lambda_max_scale * trendfilter:::get_lambda_max(x, y, w, k)
=======
  if (is.null(lambda)) {
    x_s <- (x - min(x)) / diff(range(x)) * length(x)
    lambda <- lambda_max_scale * trendfilter:::get_lambda_max(x_s, y, w, k)
  }
>>>>>>> bc50cd7 (update manuscript a bit)

  ## return list
  # save random seeds?
  lst <- list()
  lst[["y"]] <- y
  lst[["x"]] <- x
  lst[["w"]] <- w
  lst[["k"]] <- k
  lst[["adj_mean"]] <- adj_mean
  lst[["lambda"]] <- lambda
<<<<<<< HEAD
=======
  lst[["lambda_max_scale"]] <- lambda_max_scale
>>>>>>> bc50cd7 (update manuscript a bit)
  return(lst) # input as `instance` in problem solver
}
