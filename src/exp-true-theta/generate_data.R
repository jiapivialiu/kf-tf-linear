prob_list <- list(
    prob_design = data.table::CJ(
        len = ceiling(exp(seq(log(1e3L), log(1e5L), length = 20))),
        k = 2:5,
        design_scale = round(exp(1/(seq(1/log(.8), 1/log(.5), length=10))), 4),
        seed = sort(c(101, 36, 158, 664, 67, 845, 330, 938, 895, 923, 620, 12, 647, 411, 716, 577, 920, 773, 254, 522, 731, 83, 712, 671, 422, 452, 993, 903, 165, 89))
  )
)

#' Generate synthetic Sine signals based on specified parameters
#'
#' @param len Integer. Length of the data to be generated. Default is 10.
#' @param k Integer. Number of clusters or groups. Default is 4.
#' @param design_scale Numeric. Scale of the noise of signal locations. When `design_scale == 0`, signals are evenly spaced. Default is 0.2, i.e., 20%.
#' @param lambda Numeric. Regularization parameter for the trend filtering. Default is 1.
#' @param ...
#'
#' @return A list containing the generated data and problem designs.
#' #'
#' @examples
#' data_generator()
data_generator <- function(data = NULL, job, len = 10L, k = 3L, design_scale = .7, lambda = 1, seed = 1220, ...) {
  if (!is.integer(len)) 
    len <- floor(len)

  ############### Based on Data Locations ###############
  set.seed(seed)
  if (design_scale == 0)
    x <- 1:len
  else if (design_scale < 0) 
    stop("design_scale must be non-negative")
  else if (design_scale > 1) 
    stop("design_scale must be less than or equal to 1")
  else { # Split data points into two segments when evenly located, i.e., `design_scale != 0`      
    # Calculate ranges for first and last segments
    range_percent <- (1 - design_scale) / 2 
    first_range <- len * range_percent
    last_range <- len * (1 - range_percent)
    # Split points evenly between segments
    half_len <- len %/% 2
    # Generate random non-repeated points for each segment
    x1 <- sort(runif(half_len, min = 1, max = first_range))
    x2 <- sort(runif(len - half_len, min = last_range, max = len))
    x <- c(x1, x2)
  }

  # Generate true `theta` of sine shape based on design locations
  c_sin <- 500 / (pi * len) # controls the number of periods within [1, len]
  theta <- sin(c_sin * x) + 10

  ############### Based on Adjusted Design Locations ###############
  # scale sine signal locations for visualization
  #x <- x / (len + 1) * 4 * pi * len / 100 # 2 periods
  x <- (x - min(x)) / diff(range(x)) * len

  ## Compute linear system matrix A
  w <- rep(1 / len, len)
  Dkx <- dspline::d_mat(k, x, FALSE)
  #DtDkx <- Matrix::crossprod(Dkx)
  #A <- diag(w) + lambda * DtDkx 
  #b <- A %*% theta
  #b <- b[,1]
  #y <- b * len # divided by w=1/n on both sides
  y <- Matrix::crossprod(Dkx, Dkx %*% theta)
  y <- as.numeric(lambda * y + theta)
  #y <- y + rnorm(len, sd = noise_scale * sd(y)) # add noise to the signal

  ############### Return List ###############
  lst <- list()
  lst[["theta"]] <- theta
  lst[["y"]] <- y
  lst[["x"]] <- x
  lst[["w"]] <- w
  lst[["mn"]] <- numeric(len - k)
  lst[["lambda"]] <- lambda

  return(lst) # input as `instance` in problem solver
}
