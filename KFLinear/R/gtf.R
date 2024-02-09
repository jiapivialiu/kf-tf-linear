#' Gaussian trend filtering
#'
#' @param y observed signals
#' @param korder degree of piecewise polynomials
#' @param w weights on signals
#' @param x data locations
#' @param lambda primal parameter
#' @param rho dual parameter
#' @param theta_step method to compute theta step: 1. matrix inverse using QR
#' decomposition, 2. Kalman filter
#' @param maxiter maximal iterates in ADMM
#'
#' @return model
#' @export
#'
#' @examples
#' n <- 100
#' k <- 4
#' lambda <- 20; rho <- 20
#' set.seed(1027)
#' x <- 1:n # cumsum(runif(n, 0, 2))
#' w <- sample(1e2L, size = n, replace = TRUE)
#' theta <- sin(x * pi * 2)
#' y <- theta + rnorm(n, 0, .1)
#' out <- gtf(y, k, w, x, lambda, rho, "qr", maxiter = 1e2L)
#' out2 <- gtf(y, k, w, x, lambda, rho, "kf", maxiter = 1e2L)
gtf <- function(
    y,
    korder = 3L,
    w = rep(1, n),
    x = 1:n,
    lambda,
    rho,
    theta_step = c("qr", "kf"),
    maxiter = 1e4L) {
  n <- length(y)
  theta <- double(n)

  if(theta_step == "qr") {
    mod <- admm_gauss_test(
      maxiter, n, korder, y, x, w, double(n - korder), double(n - korder),
      rho, lambda / rho, 1e-6
    )
  } else {
    mod <- admm_gauss_kf_test(
      maxiter, n, korder, y, x, w, double(n - korder), double(n - korder),
      rho, lambda / rho, 1e-6
    )
  }

  return(mod)
}

