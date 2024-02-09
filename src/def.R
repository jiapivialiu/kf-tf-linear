library(KFLinear)

## comparing single theta-step:
set.seed(632)
n <- 1e4L
x <- 1:n #cumsum(runif(n, 0, 2))
w <- sample(1e2L, size = n, replace = TRUE) #rep(1, n)
rho <- 20
k <- 4
c <- double(n-k)
theta <- sin(x * pi * 2)
y <- theta + rnorm(n, 0, .1)

Dkx <- dspline::d_mat(k, x, FALSE)
that <- solve(diag(w) + n*rho * Matrix::crossprod(Dkx),
              diag(w) %*% y + n*rho * t(as.matrix(Dkx)) %*% c)
that<- drop(that)

kf_theta <- KFLinear:::theta_unit_kf(n, k, y, x, w, c, rho)
#kf_theta2 <- KFLinear:::kftf_cpp_test(y,k,w,x,c,n*rho)
qr_theta <- KFLinear:::theta_unit_qr(n, k, y, x, w, c, rho)

library(testthat)
test_that("",
          {
            kf_theta <- KFLinear:::theta_unit_kf(n, k, y, x, w, c, rho)
            qr_theta <- KFLinear:::theta_unit_qr(n, k, y, x, w, c, rho)
            expect_equal(kf_theta, qr_theta, tolerance = 1e-10)
            expect_equal(kf_theta, that, tolerance = 1e-10)
            expect_equal(qr_theta, that, tolerance = 1e-10)
          })

plot(y)
lines(kf_theta, col='red')
lines(qr_that, col='blue')
lines(that)

library(microbenchmark)
microbenchmark(
  kf_theta <- KFLinear:::theta_unit_kf(n, k, y, x, w, c, rho),
  qr_theta <- KFLinear:::theta_unit_qr(n, k, y, x, w, c, rho),
  check='equivalent',
  times = 10L
)
## long sequences & large `k`


