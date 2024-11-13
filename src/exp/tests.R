# tests.R

id1.1 <- findExperiments(prob.pars = (len == 1e2L && k == 2L && lambda_max_scale == .00001), 
                         algo.pars = (linear_solver == "qr"))$job.id
id1.2 <- findExperiments(prob.pars = (len == 1e2L && k == 3L && lambda_max_scale == .0001), 
                         algo.pars = (linear_solver == "qr"))$job.id
id1.3 <- findExperiments(prob.pars = (len == 1e2L && k == 4L && lambda_max_scale == .001), 
                         algo.pars = (linear_solver == "qr"))$job.id
id2.1 <- findExperiments(prob.pars = (len == 1e2L && k == 2L && lambda_max_scale == .00001), 
                         algo.pars = (linear_solver == "kf"))$job.id
id2.2 <- findExperiments(prob.pars = (len == 1e2L && k == 3L && lambda_max_scale == .0001), 
                         algo.pars = (linear_solver == "kf"))$job.id
id2.3 <- findExperiments(prob.pars = (len == 1e2L && k == 4L && lambda_max_scale == .001), 
                         algo.pars = (linear_solver == "kf"))$job.id

testJob(id = id1.1[1])
testJob(id = id1.2[1])
testJob(id = id1.3[1])
testJob(id = id2.1[1])
testJob(id = id2.2[1])
testJob(id = id2.3[1])
