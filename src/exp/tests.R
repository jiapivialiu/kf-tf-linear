# tests.R

<<<<<<< HEAD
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
=======
id1.1 <- findExperiments(prob.pars = (len == 1e4L && k == 2L && signal_shape == "adj_sine"), 
                         algo.pars = (linear_solver == "qr"))$job.id
id1.2 <- findExperiments(prob.pars = (len == 1e4L && k == 3L && signal_shape == "sine"), 
                         algo.pars = (linear_solver == "qr"))$job.id
id1.3 <- findExperiments(prob.pars = (len == 1e4L && k == 4L && lambda_max_scale == 1e-4), 
                         algo.pars = (linear_solver == "qr"))$job.id
id2.1 <- findExperiments(prob.pars = (len == 1e4L && k == 2L && lambda_max_scale == 1e-4), 
                         algo.pars = (linear_solver == "kf"))$job.id
id2.2 <- findExperiments(prob.pars = (len == 1e4L && k == 3L && lambda_max_scale == 1e-4), 
                         algo.pars = (linear_solver == "kf"))$job.id
id2.3 <- findExperiments(prob.pars = (len == 1e4L && k == 4L && lambda_max_scale == 1e-4), 
>>>>>>> bc50cd7 (update manuscript a bit)
                         algo.pars = (linear_solver == "kf"))$job.id

testJob(id = id1.1[1])
testJob(id = id1.2[1])
testJob(id = id1.3[1])
testJob(id = id2.1[1])
testJob(id = id2.2[1])
testJob(id = id2.3[1])
