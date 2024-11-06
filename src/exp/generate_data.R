## create problems -------------
prob_list <- list(
  prob_design_pilot = data.table::CJ(
    len = c(100L, 316L, 1000L, 3162L, 1e4L), # floor(exp(seq(log(1e2L), log(1e4L), length = 5))),
    k = 2L:4L,
    equal_design = c(TRUE, FALSE),
    even_weights = c(TRUE, FALSE),
    zero_adj_mean = c(TRUE, FALSE),
    signal_shape = c("v_shape", "sine"),
    noise_scale = c(0.0, 0.2)
  )
)

## generate data -----------------------
data_generator <- function(
    data = NULL, job, len = 10L, k = 4L, equal_design = TRUE, even_weights = TRUE, zero_adj_mean = TRUE, signal_shape = "v_shape", noise_scale = 0.0, lambda_max_scale = 0.01, ...) {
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
  }

  # Generate Sine curves with random noises
  # Use switch to select the desired signal shape
  y0 <- switch(signal_shape,
    "sine" = sin(x),
    "v_shape" = c((len / 2):1, 1:(len / 2)) + 1,
    stop("Invalid shape option")
  ) # Error handling for invalid option
  # Add noises to signals
  y <- y0 + noise_scale * rnorm(len)

  # Generate random mean adjustments
  if (zero_adj_mean) adj_mean <- numeric(len - k) else adj_mean <- rnorm(len - k)

  # choose a medium-size lambda
  lambda <- lambda_max_scale * trendfilter:::get_lambda_max(x, y, w, k)

  ## return list
  # save random seeds?
  lst <- list()
  lst[["y"]] <- y
  lst[["x"]] <- x
  lst[["w"]] <- w
  lst[["k"]] <- k
  lst[["adj_mean"]] <- adj_mean
  lst[["lambda"]] <- lambda
  return(lst) # input as `instance` in problem solver
}
