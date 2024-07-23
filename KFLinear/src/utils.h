#ifndef __UTILS_H
#define __UTILS_H

Rcpp::NumericVector evec_to_nvec(Eigen::VectorXd evec);
Eigen::VectorXd nvec_to_evec(Rcpp::NumericVector nvec);
Eigen::SparseMatrix<double> get_Dtil(int k, Eigen::VectorXd xd);
Eigen::SparseMatrix<double> get_D(int k, Eigen::VectorXd xd);
Eigen::VectorXd doDv(Eigen::VectorXd v, int k, Eigen::VectorXd xd);
Eigen::VectorXd doDtv(Eigen::VectorXd v, int k, Eigen::VectorXd xd);
double one_norm(Eigen::VectorXd const& z);
double pois_obj(int ord,
                Eigen::VectorXd const& y,
                Eigen::VectorXd const& x,
                Eigen::VectorXd const& w,
                Eigen::VectorXd& theta,
                double lambda);
Eigen::VectorXd gaussianized_data(Eigen::VectorXd const& y,
                                  Eigen::VectorXd const& w,
                                  Eigen::VectorXd& theta);
double line_search(double s,
                   double lambda,
                   double alpha,
                   double gamma,
                   Eigen::VectorXd const& y,
                   Eigen::VectorXd const& x,
                   Eigen::VectorXd const& w,
                   int n,
                   int ord,
                   Eigen::VectorXd& theta,
                   Eigen::VectorXd& theta_old,
                   int M);

int fact(int k);
double dij(int k, Eigen::VectorXd xd, int i, int j);
Eigen::MatrixXd b_mat(int k, Eigen::VectorXd xd, Eigen::VectorXi row_idx);
Eigen::MatrixXd computePtemp(Eigen::MatrixXd A, Eigen::MatrixXd P);

Eigen::MatrixXd smat_to_mat(const Eigen::SparseMatrix<double>& sparseMat);
Eigen::MatrixXd smat_to_mat2(const Eigen::SparseMatrix<double>& sparseMat, int k);
#endif
