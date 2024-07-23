devtools::clean_dll()
devtools::load_all()

n <- 10
k <- 3
lambda <- 20
rho <- 20
set.seed(1027)
x <- cumsum(runif(n, 0, 2))
x <- x / max(x)
w <- sample(1e2L, size = n, replace = TRUE)
w <- w / mean(w)
theta <- sin(x * pi * 2)
c <- sample(10L, n - k, replace = TRUE)
y <- theta + rnorm(n, 0, .1)
# out <- gtf(y, k, w, x, lambda, rho, "qr", maxiter = 1e2L)
out <- kftf_cpp_test(y, k, w, x, c, rho * n)
