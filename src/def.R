library(KFLinear)

## comparing single theta-step:
set.seed(632)
n <- 1e3L
x <- cumsum(runif(n, 0, 2))
x <- x / max(x)
w <- sample(1e2L, size = n, replace = TRUE) #rep(1, n)
w <- w / mean(w)
rho <- 20
k <- 4
c <- rnorm(n-k, 2, 1)
theta <- sin(x * pi * 2)
y <- theta + rnorm(n, 0, .1)

Dkx <- dspline::d_mat(k, x*n, FALSE)
that <- solve(diag(w) + n*rho * Matrix::crossprod(Dkx),
              diag(w) %*% y + n*rho * t(as.matrix(Dkx)) %*% c)
that<- drop(that)

kf_theta <- KFLinear:::theta_unit_kf(n, k, y, x*n, w, c, rho)
#kf_theta2 <- KFLinear:::kftf_cpp_test(y,k,w,x,c,n*rho)
qr_theta <- KFLinear:::theta_unit_qr(n, k, y, x*n, w, c, rho)

library(testthat)
test_that("",
          {
            #expect_equal(kf_theta, qr_theta, tolerance = 1e-4)
            expect_equal(kf_theta, that, tolerance = 1e-10)
            #expect_equal(qr_theta, that, tolerance = 1e-4)
          })

plot(x*n, that)
lines(kf_theta, col='red')
lines(qr_theta, col='blue')
lines(that)
rho <- 2
library(microbenchmark)
microbenchmark(
  kf_theta <- KFLinear:::theta_unit_kf(1, n, k, y, x, w, c, 2),
  qr_theta <- KFLinear:::theta_unit_qr(1, n, k, y, x, w, c, 2),
  times = 10L
)
## long sequences & large `k`


n <- 1e3L
x <- cumsum(runif(n, 0, 2))
x <- x / max(x)
k <- 2
Dk <- trendfilter:::get_dk_mat(k, x, TRUE)
microbenchmark(
  trendfilter:::smat_to_mat(Dk, k),
  trendfilter:::smat_to_mat2(Dk, k),
  times = 10L
)
