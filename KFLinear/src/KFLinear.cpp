#include <Rcpp.h>
#include <RcppEigen.h>
#include <Eigen/Sparse>
#include "utils.h"
#include "dptf.h"
#include "kftf.h"
#include "KFLinear.h"

// [[Rcpp::depends(RcppEigen)]]
// [[Rcpp::depends(dspline)]]

typedef Eigen::COLAMDOrdering<int> Ord;

using Eigen::SparseMatrix;
using Eigen::SparseQR;
SparseQR<SparseMatrix<double>, Ord> qradmm;

using Eigen::MatrixXd;
using Eigen::RowVectorXd;
using Eigen::VectorXd;
using Rcpp::_;
using Rcpp::IntegerVector;
using Rcpp::List;
using Rcpp::Named;
using Rcpp::NumericVector;

void admm_gauss_kf(int M,
                   int n,
                   int korder,
                   VectorXd const& y,
                   VectorXd const& x,
                   VectorXd const& w,
                   VectorXd& theta,
                   VectorXd& z,
                   VectorXd& u,
                   double rho,
                   double lam_z,
                   double tol,
                   int& iter) {
  double r_norm = 0.0;
  double s_norm = 0.0;
  VectorXd z_old(z);
  VectorXd W = theta.array().exp() * w.array();  // update the weights

  // temporary arrays
  VectorXd Dth(z.size());
  VectorXd tmp_n(n);
  VectorXd tmp_m(z.size());

  for (iter = 0; iter < M; iter++) {
    if (iter % 1000 == 0)
      Rcpp::checkUserInterrupt();
    // solve for primal variable - theta:
    kftfcpp(y, korder, W, x, z - u, n * rho, theta);
    //  solve for alternating variable - z:
    Dth = doDv(theta, korder, x);
    tmp_m = Dth + u;
    z = dptf(tmp_m, lam_z);
    // update dual variable - u:
    Dth -= z;
    u += Dth;

    // primal residuals:
    r_norm = Dth.array().square().mean();
    r_norm = sqrt(r_norm);  // sqrt(mean(pow(Dth, 2)));
    // dual residuals:
    tmp_n = doDtv(z - z_old, korder, x);
    s_norm = rho * tmp_n.array().square().mean();
    s_norm = sqrt(s_norm);  // sqrt(mean(pow(tmp_n, 2)));
    // stopping criteria check:
    if (r_norm < tol && s_norm < tol)
      break;

    // auxiliary variables update:
    z_old = z;
  }
}

void admm_gauss(int M,
                int n,
                int korder,
                VectorXd const& y,
                VectorXd const& x,
                VectorXd const& w,
                VectorXd& theta,
                VectorXd& z,
                VectorXd& u,
                double rho,
                double lam_z,
                double tol,
                int& iter) {
  double r_norm = 0.0;
  double s_norm = 0.0;
  VectorXd z_old(z);  // z.clone();

  VectorXd tmp_n(n);
  VectorXd tmp_m(z.size());
  VectorXd Dth(z.size());

  Eigen::SparseMatrix<double> Dk = get_Dtil(korder, x);
  Eigen::SparseMatrix<double> DD = Dk.transpose() * Dk;
  Eigen::SparseMatrix<double> cDD = DD * n * rho;  // a copy that doesn't change
  VectorXd W = theta.array().exp() * w.array();    // update the weights
  cDD.diagonal() += W.asDiagonal();
  qradmm.compute(cDD);

  for (iter = 0; iter < M; iter++) {
    if (iter % 1000 == 0)
      Rcpp::checkUserInterrupt();
    // solve for primal variable - theta:
    theta = doDtv(z - u, korder, x) * n * rho;
    theta.array() += W.array() * y.array();
    theta = qradmm.solve(theta);
    //  solve for alternating variable - z:
    Dth = doDv(theta, korder, x);
    tmp_m = Dth + u;
    z = dptf(tmp_m, lam_z);
    // update dual variable - u:
    u += Dth - z;

    // primal residuals:
    r_norm = Dth.array().square().mean();
    r_norm = sqrt(r_norm);
    // dual residuals:
    tmp_n = doDtv(z - z_old, korder, x);
    s_norm = rho * tmp_n.array().square().mean();
    s_norm = sqrt(s_norm);
    // stopping criteria check:
    if (r_norm < tol && s_norm < tol)
      break;

    // auxiliary variables update:
    z_old = z;
  }
}

// [[Rcpp::export]]
Rcpp::List admm_gauss_kf_test(int M,
                              int n,
                              int korder,
                              Eigen::VectorXd const& y,
                              Eigen::VectorXd const& x,
                              Eigen::VectorXd const& w,
                              Eigen::VectorXd& theta,
                              Eigen::VectorXd& z,
                              Eigen::VectorXd& u,
                              double rho,
                              double lam_z,
                              double tol,
                              int& iter) {
  admm_gauss_kf(M, n, korder, y, x, w, theta, z, u, rho, lam_z, tol, iter);
  Rcpp::List out = Rcpp::List::create(Named("primal_var") = evec_to_nvec(theta),
                                      Named("auxiliary_var") = evec_to_nvec(z),
                                      Named("dual_var") = evec_to_nvec(u));
  return out;
}

// [[Rcpp::export]]
Rcpp::List admm_gauss_test(int M,
                           int n,
                           int korder,
                           Eigen::VectorXd const& y,
                           Eigen::VectorXd const& x,
                           Eigen::VectorXd const& w,
                           Eigen::VectorXd& theta,
                           Eigen::VectorXd& z,
                           Eigen::VectorXd& u,
                           double rho,
                           double lam_z,
                           double tol,
                           int& iter) {
  admm_gauss(M, n, korder, y, x, w, theta, z, u, rho, lam_z, tol, iter);
  Rcpp::List out = Rcpp::List::create(Named("primal_var") = evec_to_nvec(theta),
                                      Named("auxiliary_var") = evec_to_nvec(z),
                                      Named("dual_var") = evec_to_nvec(u));
  return out;
}
