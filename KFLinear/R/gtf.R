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
#' @return
#' @export
#'
#' @examples
#' set.seed(1027)
#' n <- 100
#' x <- cumsum(runif(n, 0, 2))
#' w <- rep(1, n)
#' k <- 4
#' c <- double(n-k)
#' lambda <- 20; rho <- 20
#' theta <- sin(x * pi * 2)
#' y <- theta + rnorm(n, 0, .1)
#' out <- gtf(y, k, w, x, lambda, rho, 1)
#' out2 <- gtf(y, k, w, x, lambda, rho, 2)
gtf <- function(
    y,
    korder = 3L,
    w = rep(1, n),
    x = 1:n,
    lambda,
    rho,
    theta_step = 1,
    maxiter = 1e7L) {
  n <- length(y)
  theta <- double(n)

  mod <- switch(theta_step,
                1:admm_gauss_test(
                  maxiter, n, korder, y, x, w, theta, double(n - korder), double(n - korder),
                  rho, lambda / rho, 1e-6, integer(1)
                ),
                2:admm_gauss_kf_test(
                  maxiter, n, korder, y, x, w, theta, double(n - korder), double(n - korder),
                  rho, lambda / rho, 1e-6, integer(1)
                ),
                admm_gauss_kf_test(
                  maxiter, n, korder, y, x, w, theta, double(n - korder), double(n - korder),
                  rho, lambda / rho, 1e-6, integer(1)
                )
  )

  return(mod)
}
