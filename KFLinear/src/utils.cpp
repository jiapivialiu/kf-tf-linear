#include <Rcpp.h>
#include <RcppEigen.h>
#include <Eigen/Sparse>
#include <RcppEigen.h>
#include <dspline.h>
#include "utils.h"

using namespace Eigen;
using namespace Rcpp;

NumericVector evec_to_nvec(VectorXd evec) {
  NumericVector nvec(wrap(evec));
  return nvec;
}

VectorXd nvec_to_evec(NumericVector nvec) {
  VectorXd evec = as<Eigen::Map<VectorXd>>(nvec);
  return evec;
}

// [[Rcpp::export]]
Eigen::SparseMatrix<double> get_Dtil(int k, Eigen::VectorXd xd) {
  NumericVector xn(xd.data(), xd.data() + xd.size());
  int n = xn.size();
  return dspline::rcpp_b_mat(k, xn, false, Rcpp::seq(0, n - k - 1), true);
}

// [[Rcpp::export]]
Eigen::SparseMatrix<double> get_D(int k, Eigen::VectorXd xd) {
  k++;
  NumericVector xn(xd.data(), xd.data() + xd.size());
  int n = xn.size();
  return dspline::rcpp_b_mat(k, xn, true, Rcpp::seq(0, n - k - 1), true);
}

// [[Rcpp::export]]
Eigen::VectorXd doDv(Eigen::VectorXd v, int k, Eigen::VectorXd xd) {
  NumericVector vn(v.data(), v.data() + v.size());
  NumericVector xn(xd.data(), xd.data() + xd.size());
  NumericVector Dv = dspline::rcpp_d_mat_mult(vn, k, xn, false, false);
  return nvec_to_evec(Dv);
}

// [[Rcpp::export]]
Eigen::VectorXd doDtv(Eigen::VectorXd v, int k, Eigen::VectorXd xd) {
  NumericVector vn(v.data(), v.data() + v.size());
  NumericVector xn(xd.data(), xd.data() + xd.size());
  NumericVector Dtv = dspline::rcpp_d_mat_mult(vn, k, xn, false, true);
  return nvec_to_evec(Dtv);
}

// [[Rcpp::export]]
double one_norm(Eigen::VectorXd const& z) {
  double out = z.array().abs().sum();
  return out;
}

// [[Rcpp::export]]
double pois_obj(int ord,
                Eigen::VectorXd const& y,
                Eigen::VectorXd const& x,
                Eigen::VectorXd const& w,
                Eigen::VectorXd& theta,
                double lambda) {
  VectorXd Dtheta = doDv(theta, ord, x);
  VectorXd v = -y.array() * theta.array() + w.array() * theta.array().exp();
  double obj = v.mean() + lambda * Dtheta.array().abs().sum();
  return obj;
}

// [[Rcpp::export]]
Eigen::VectorXd gaussianized_data(Eigen::VectorXd const& y,
                                  Eigen::VectorXd const& w,
                                  Eigen::VectorXd& theta) {
  int n = y.size();
  VectorXd out(n);
  for (int i = 0; i < n; i++) {
    if (w(i) * exp(theta(i)) > 1e-3) {
      out(i) = y(i) * exp(-theta(i)) / w(i) - 1 + theta(i);
    } else {  // deal with overflow using approximation
      out(i) = y(i) - exp(theta(i)) / w(i) + theta(i);
    }
  }
  return out;
}

/**
 * Backtracking line search for proximal Newton method
 * @param s step size
 * @param alpha
 * @param gamma contraction factor
 */
// [[Rcpp::export]]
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
                   int M) {
  VectorXd dir = theta - theta_old;
  // double bound;
  double gradient;
  double bound_s = 0.0;
  VectorXd grad_g(n);
  VectorXd Dv(n);

  // initialize upper bound
  VectorXd temp = dir.array() * (w.array() * theta.array().exp() - y.array());
  double bound = temp.mean();

  VectorXd Dth = doDv(theta, ord, x);
  VectorXd Dth_old = doDv(theta_old, ord, x);
  double Dth_old_norm = one_norm(Dth_old);
  bound += lambda * (one_norm(Dth) - Dth_old_norm);
  VectorXd exp_theta_old = theta_old.array().exp();

  s = 1;  // initial step length
  for (int i = 0; i < M; i++) {
    // compute gradient: f(theta_old + s * dir) - f(theta_old)
    grad_g = -s * dir.array() * y.array() +
             w.array() * (theta_old.array() + s * dir.array()).exp() -
             w.array() * exp_theta_old.array();
    Dv = Dth_old + s * (Dth - Dth_old);  // if s=1, Dv stays same
    gradient = grad_g.mean() + lambda * (one_norm(Dv) - Dth_old_norm);

    // adjust upper bound: alpha * s * (f'(theta_old))^T * dir
    bound_s = bound * alpha * s;

    // check the Armijo (sufficient decrease) condition
    if (gradient <= bound_s)
      break;
    else
      s *= gamma;
  }
  return s;
}

/*
 * dspline function
 */
int fact(int k) {
  int a = 1;
  for (int i = 1; i <= k; i++)
    a *= i;
  return a;
}

/*
 * dspline function, but with Eigen objects
 */
double dij(int k, Eigen::VectorXd xd, int i, int j) {
  if (i <= j && j <= i + k) {
    double w = fact(k);
    for (int l = i; l < i + k + 1; l++) {
      if (l != j) {
        w /= xd(j) - xd(l);
      }
    }
    return w;
  } else
    return 0;
}

/*
 * modified dspline function to not form sparse matrix, but keep the triplets
 */
// [[Rcpp::export]]
Eigen::MatrixXd b_mat(int k, Eigen::VectorXd xd, Eigen::VectorXi row_idx) {
  // Compute number of nonzero elements for D. We do so by computing nonzeros
  // per row (discrete derivative vector). Start by guessing k+1 nonzeros per
  // row, then if needed, adjust for rows that give lower order derivatives
  int n_row = row_idx.size();

  // Now construct D in sparse triplet format
  Eigen::MatrixXd b_list(n_row, k + 1);
  int j_start, j_end;
  double x;
  for (int i = 0; i < n_row; i++) {
    j_start = row_idx(i) > 0 ? row_idx(i) : 0;
    j_end = row_idx(i) + k;
    for (int j = j_start; j <= j_end; j++) {
      x = dij(k, xd, row_idx(i), j);
      // Trend filtering weighting (only applies to k >= 0)
      b_list(i, j - row_idx(i)) = x;
    }
  }
  return b_list;
}

// in-place computation of Ptemp given P and A
Eigen::MatrixXd computePtemp(Eigen::MatrixXd A, Eigen::MatrixXd P) {
  int k = P.rows();
  Eigen::MatrixXd temp = A.row(0) * P;
  Eigen::MatrixXd var = A.row(0) * temp.transpose();

  // in-place block replacement starting from the last component:
  P.block(1, 1, k - 1, k - 1).reverse() = P.block(0, 0, k - 1, k - 1).reverse();
  P(0, 0) = var(0, 0);
  temp.conservativeResize(1, k - 1);  // drop the last component
  P.block(0, 1, 1, k - 1) = temp;
  P.block(1, 0, k - 1, 1) = temp.transpose();
  return P;
}

// [[Rcpp::export]]
Eigen::MatrixXd smat_to_mat(const Eigen::SparseMatrix<double>& sparseMat) {
    std::vector<std::vector<double>> nonzeroBands;
    
    // Iterate over nonzero coefficients in each row of the sparse matrix
    for (int k = 0; k < sparseMat.outerSize(); ++k) {
        std::vector<double> rowNonzeros(0);
        for (SparseMatrix<double>::InnerIterator it(sparseMat, k); it; ++it) {
            rowNonzeros.push_back(it.value());
        }
        nonzeroBands.push_back(rowNonzeros);
    }
    
    // Create the dense matrix with the appropriate size
    MatrixXd denseMat(nonzeroBands.size(), nonzeroBands[0].size());
    denseMat.setZero();  // Initialize to zero

    //// Fill the dense matrix with the nonzero bands
    //for (int i = 0; i < nonzeroBands.size(); ++i) {
    //    for (int j = 0; j < nonzeroBands[i].size(); ++j) {
    //        denseMat(i, j) = nonzeroBands[i][j];
    //    }
    //}
    
    return denseMat;
}


// [[Rcpp::export]]
Eigen::MatrixXd smat_to_mat2(const Eigen::SparseMatrix<double>& sparseMat, int k) {
    MatrixXd denseMat(sparseMat);
    int n = denseMat.rows();
    MatrixXd Dseq(n, k+1);
    
    
    for (int i = 0; i < n; i++) {
      for (int j = 0; j < k + 1; j++) {
        Dseq(i, j) = denseMat(i, i+j);
      }
    }
    
    return Dseq;
}
