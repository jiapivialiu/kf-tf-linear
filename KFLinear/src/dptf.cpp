#include <Rcpp.h>
#include <RcppEigen.h>
#include <Rinternals.h>
#include <Rmath.h>
#include <stdlib.h>
#include <stdio.h>
extern "C" {
#include "tf_dp.h"
}
#include "utils.h"
#include "dptf.h"

// [[Rcpp::depends(RcppEigen)]]

using namespace Eigen;

/**
 * Filter mean (i.e., exponential of natural parameter) trend for 0th-order
 * unweighted Poisson trend filtering
 * @param y signal length
 * @param lam hyperparameter
 * @return filtered mean (exponential of natural parameter) trend
 */
// [[Rcpp::export]]
Eigen::VectorXd dptf(Eigen::VectorXd y, double lam) {
  int n = y.size();
  const double* y_ptr = y.data();
  double* beta_ptr = new double[n];
  tf_dp(n, const_cast<double*>(y_ptr), lam, beta_ptr);
  Eigen::Map<Eigen::VectorXd> result(beta_ptr, n);
  Eigen::VectorXd beta = result;
  delete[] beta_ptr;
  return beta;
}
