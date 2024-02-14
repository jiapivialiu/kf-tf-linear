library(testthat)
library(Matrix)

set.seed(1027)
n <- 100
xu <- cumsum(runif(n, 0, 2))
xu <- xu / max(xu)
x <- 1:n / n
not_w <- rep(1, n)
w <- sample(n, size = n, replace = TRUE)
w <- w / mean(w)
rho <- 20
k <- 4
no_c <- double(n - k)
cc <- rnorm(n - k, 2, 1) # I hate naming things c, due to overwriting c()

theta <- sin(x * pi * 2) # always the same, despite spacing
y <- theta + rnorm(n, 0, .1)

Dk <- dspline::d_mat(k, x * n, FALSE)
Dkx <- dspline::d_mat(k, xu * n, FALSE)


test_that("test a single theta-step", {
  set.seed(1027)
  n <- 100
  x <- cumsum(runif(n, 0, 2))
  w <- rep(1, n)
  rho <- 20
  k <- 4
  c <- double(n - k)

  theta <- sin(x * pi * 2)
  y <- theta + rnorm(n, 0, .1)

  Dkx <- dspline::d_mat(k, x, FALSE)
  that <- solve(
    diag(w) + n * rho * Matrix::crossprod(Dkx),
    diag(w) %*% y + n * rho * t(as.matrix(Dkx)) %*% c
  )

  kf_theta <- theta_unit_kf(n, k, y, x, w, c, rho)
  qr_theta <- theta_unit_qr(n, k, y, x, w, c, rho)
  expect_equal(kf_theta, drop(that), tolerance = 1e-4)
  expect_equal(qr_theta, drop(that), tolerance = 1e-1)
})

test_that("test ADMM for GTF", {
  M <- 10

  set.seed(127)
  n <- 100
  x <- 1:n
  w <- rep(1, n)
  rho <- 20
  k <- 4
  c <- double(n - k)
  tol <- 1e-6

  theta <- sin(x * pi * 2)
  y <- theta + rnorm(n, 0, .1)

  modkf <- admm_gauss_kf_test(1e3L, n, k, y, x, w, double(n - k), double(n - k), rho, 1, tol)
  modqr <- admm_gauss_test(1e3L, n, k, y, x, w, double(n - k), double(n - k), rho, 1, tol)

  expect_equal(modqr$primal_var, modkf$primal_var, tolerance = 1e-4)
  expect_equal(modqr$auxiliary_var, modkf$auxiliary_var, tolerance = 1e-4)
  expect_equal(modqr$dual_var, modkf$dual_var, tolerance = 1e-4)
})
