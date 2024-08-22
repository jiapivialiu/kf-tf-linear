## create problems -------------
prob_list <- list(
  prob_design = data.table::CJ(
    len = exp(seq(log(1e3L), log(5e4L), length = 20)),
    k = c(2,3)
  )
)

## generate data -----------------------
data_generator <- function(data = NULL, job, len, k, ...) {
    len <- floor(len)
    x <- 1:len / (len + 1) * 2 * pi
    w <- rep(1, len)
    y <- sin(x) + .2 * rnorm(len)
    
    lambda <- 0.01 * trendfilter:::get_lambda_max(x, y, w, k)
    
    ## return list
    lst <- list()
    lst[["y"]] <- y
    lst[["x"]] <- x
    lst[["w"]] <- w
    lst[["k"]] <- k
    lst[["lambda"]] <- lambda
    return(lst) # input as `instance` in problem solver
  }
