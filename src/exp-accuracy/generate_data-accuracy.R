## create problems -------------
prob_list <- list(
  prob_design = data.table::CJ(
    len = 300
  )
)

## generate data -----------------------
data_generator <-
  function(data = NULL,
           job,
           len = 300,
           ...) {
    
    
    
    
    ## return list
    lst <- list()
    lst[["y"]] <- y
    lst[["x"]] <- x
    lst[["w"]] <- w
    lst[['nlambda']] <- nlambda
    return(lst) # input as `instance` in problem solver
  }
