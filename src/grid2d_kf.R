# grid2d_kf.R
# R wrapper for consensus ADMM with KF solver on 2D grids.
# Solves: argmin_{theta} (1/2)||y - theta||^2
#         + lambda * sum_j ||D^{(k+1)} theta_j||_1
# where j indexes row and column paths of the grid.
#
# ---- Function provenance ----
# consensus_admm_grid (C++) — see consensus_admm_kf.cpp header for details
# Kronecker penalty convention (D_nr ⊗ I_nc ; I_nr ⊗ D_nc) follows
#   tflattices::etfgrid  (dajmcdon/tflattices)

Rcpp::sourceCpp(here::here("src", "consensus_admm_kf.cpp"))

#' Consensus ADMM with Kalman filter for grid trend filtering
#'
#' @param y      n_row x n_col numeric matrix (the observed grid signal).
#' @param korder Integer vector of length 2: polynomial order per dimension.
#'               Currently both must be equal. Default c(2L, 2L).
#' @param lambda Positive scalar regularization parameter.
#' @param rho    ADMM penalty for alpha-z coupling. Default 1.0.
#' @param gamma  ADMM penalty for z-theta consensus. Default 1.0.
#' @param max_iter Maximum ADMM iterations. Default 500.
#' @param tol    Convergence tolerance on primal/dual residuals. Default 1e-6.
#'
#' @return A list with components:
#'   \item{theta}{n_row x n_col matrix of smoothed estimates.}
#'   \item{y}{n_row x n_col matrix of original observations.}
#'   \item{objective}{Final objective value.}
#'   \item{primal_res}{Vector of primal residuals per iteration.}
#'   \item{dual_res}{Vector of dual residuals per iteration.}
#'   \item{iters}{Number of ADMM iterations used.}
grid2d_kf <- function(y, korder = c(2L, 2L), lambda = 1.0,
                      rho = 1.0, gamma = 1.0,
                      max_iter = 500L, tol = 1e-6) {
  stopifnot(is.matrix(y))
  stopifnot(length(korder) == 2L, korder[1] == korder[2])
  k <- as.integer(korder[1])

  nr <- nrow(y)
  nc <- ncol(y)

  # Column-major flattening (R default). The ADMM internally interprets the
  # vector with "row paths" as consecutive nc-element blocks and "column paths"
  # as stride-nc elements. This matches the Kronecker convention
  # D = [D_nr ⊗ I_nc ; I_nr ⊗ D_nc] used by tflattices::etfgrid.
  y_vec <- as.numeric(y)

  result <- consensus_admm_grid(y_vec, nr, nc, k,
                                lambda, lambda,
                                rho, gamma,
                                as.integer(max_iter), tol)

  # Reshape theta back to nr x nc matrix (column-major)
  result$theta <- matrix(result$theta, nrow = nr, ncol = nc)
  result$y <- y
  result
}
