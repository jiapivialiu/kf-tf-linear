id1 <- findExperiments(prob.pars = (len == 1e3L, nlambda == 10L), 
                       algo.pars = (method == "sparse_qr"))
id2 <- findExperiments(prob.pars = (len == 1e3L, nlambda == 10L), 
                       algo.pars = (method == "kf"))


testJob(id = id18$job.id)