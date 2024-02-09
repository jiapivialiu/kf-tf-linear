#include <Rcpp.h>
#include <RcppEigen.h>
#include <Eigen/Sparse>
#include <Eigen/Core>
#include <dspline.h>
#include "utils.h"
#include "kftf.h"

// [[Rcpp::depends(RcppEigen)]]
// [[Rcpp::depends(dspline)]]

using Eigen::Map;
using Eigen::MatrixXd;
using Eigen::RowVectorXd;
using Eigen::VectorXd;
using Rcpp::_;
using Rcpp::IntegerVector;
using Rcpp::List;
using Rcpp::Named;
using Rcpp::NumericVector;

// Always prefix the types in function signatures
void f1step(double y,
            const Eigen::VectorXd& c,
            const Eigen::RowVectorXd& Z,
            const Eigen::MatrixXd& ZZ,
            double H,
            const Eigen::MatrixXd& A,
            const Eigen::MatrixXd& RQR,
            Eigen::VectorXd& a,
            Eigen::MatrixXd& P,
            double& vt,
            double& Ft,
            Eigen::VectorXd& Kt) {
  VectorXd a_temp = A * a + c;
  MatrixXd Ptemp = A * P * A.transpose() + RQR;

  vt = y - Z * a_temp;
  Ft = Z * Ptemp * Z.transpose() + H;
  Kt = Ptemp * Z.transpose();
  a = a_temp + Kt * vt / Ft;
  P = Ptemp - Kt * Z * Ptemp / Ft;

  // symmetrize
  Ptemp = P;
  Ptemp += P.transpose();
  P = Ptemp / 2;

  // Some entries of P can be _really_ small in magnitude, set them to 0
  // but maintain symmetric / posdef
  for (int i = 0; i < P.rows(); i++) {
    for (int j = 0; j <= i; j++) {
      if (abs(P(i, j)) < 1e-30) {
        if (i == j) {
          P.row(i).setZero();
          P.col(i).setZero();
        } else {
          P(i, j) = 0;
          P(j, i) = 0;
        }
      }
    }
  }
}

// [[Rcpp::export]]
Rcpp::List f1step_test(double y,
                       Eigen::RowVectorXd Z,
                       double H,
                       Eigen::MatrixXd A,
                       Eigen::MatrixXd RQR,
                       Eigen::VectorXd a,
                       Eigen::MatrixXd P) {
  MatrixXd ZZ = Z.transpose() * Z;
  double vt;
  double Ft;
  VectorXd Kt(a);
  VectorXd c(a.size());
  f1step(y, c, Z, ZZ, H, A, RQR, a, P, vt, Ft, Kt);

  List list = List::create(Named("a") = a, _["P"] = P, _["vt"] = vt,
                           _["Ft"] = Ft, _["Kt"] = Kt);
  return list;
}

void df1step(double y,
             const Eigen::VectorXd& c,
             const Eigen::RowVectorXd& Z,
             double H,
             const Eigen::MatrixXd& A,
             const Eigen::MatrixXd& RQR,
             Eigen::VectorXd& a,
             Eigen::MatrixXd& P,
             Eigen::MatrixXd& Pinf,
             int& rankp,
             double& vt,
             double& Ft,
             double& Finf,
             Eigen::VectorXd& Kt,
             Eigen::VectorXd& Kinf) {
  double tol = 1.490116e-08;  // sqrt(.Machine$double.eps);
  int k = a.size();
  MatrixXd Ptemp(k, k);
  MatrixXd Ptemp2(k, k);

  a = A * a + c;
  P = A * P * A.transpose() + RQR;
  Pinf = A * Pinf * A.transpose();

  vt = y - Z * a;
  Kt = P * Z.transpose();
  Ft = Z * Kt + H;
  Kinf = Pinf * Z.transpose();
  Finf = Z * Kinf;

  if (Finf > tol) {  // should always happen
    a += vt * Kinf / Finf;
    P += Ft * Kinf * Kinf.transpose() / pow(Finf, 2);
    P -= Kt * Kinf.transpose() / Finf + Kinf * Kt.transpose() / Finf;
    Pinf -= Kinf * Kinf.transpose() / Finf;
    rankp--;
  } else {  // should never happen
    Finf = 0;
    if (Ft > tol) {
      a += vt * Kt / Ft;
      P -= Kt * Kt.transpose() / Ft;
    }
  }
  if (Ft < tol)
    Ft = 0;

  // symmetrize
  Ptemp = P;
  Ptemp += P.transpose();
  P = Ptemp / 2;
  Ptemp = Pinf;
  Ptemp += Pinf.transpose();
  Pinf = Ptemp / 2;

  // Fix possible negative definiteness, should never happen
  for (int i = 0; i < k; i++) {
    if (P(i, i) < 0) {
      P.row(i).setZero();
      P.col(i).setZero();
    }
    if (Pinf(i, i) < 0) {
      Pinf.row(i).setZero();
      Pinf.col(i).setZero();
    }
  }
}

// [[Rcpp::export]]
Rcpp::List df1step_test(double y,
                        Eigen::RowVectorXd Z,
                        double H,
                        Eigen::MatrixXd A,
                        Eigen::MatrixXd RQR,
                        Eigen::VectorXd a,
                        Eigen::MatrixXd P,
                        Eigen::MatrixXd Pinf,
                        int rankp) {
  double vt;
  double Ft;
  double Finf;
  VectorXd Kt(a);
  VectorXd Kinf(a);
  VectorXd c(a.size());
  df1step(y, c, Z, H, A, RQR, a, P, Pinf, rankp, vt, Ft, Finf, Kt, Kinf);

  Rcpp::List out = Rcpp::List::create(Named("vt") = vt, _["Ft"] = Ft,
                                      _["Finf"] = Finf, _["a"] = a, _["P"] = P,
                                      _["Pinf"] = Pinf, _["rankp"] = rankp);
  return out;
}

void kftfcpp(const Eigen::VectorXd& y,
             int k,
             const Eigen::VectorXd& weights,
             const Eigen::VectorXd& x,
             const Eigen::VectorXd& c,
             double lambda,
             Eigen::VectorXd& theta) {
  VectorXd wsqrt = weights.array().sqrt();
  VectorXd yw = y.array() * wsqrt.array();
  int n = y.size();

  // define transition matrix A
  MatrixXd A = Eigen::MatrixXd::Zero(k, k);
  NumericVector xd(x.data(), x.data() + x.size());
  Eigen::SparseMatrix<double> Dseq =
      dspline::rcpp_b_mat(k, xd, false, Rcpp::seq(0, n - k - 1), true);
  // get_Dtil(k, xd);
  // equiv: dspline::rcpp_b_mat(k, xd, false, Rcpp::seq(0, n - k - 1), true);
  // equiv: dspline::rcpp_b_mat(k, xd, false, Rcpp::seq(k, n - 1), false);
  for (int i = 0; i < k - 1; i++) {
    A(i + 1, i) = 1;
  }
  double s = -1;

  RowVectorXd Z = Eigen::RowVectorXd::Zero(k);
  MatrixXd ZZ = Eigen::MatrixXd::Zero(k, k);
  VectorXd H = Eigen::VectorXd::Ones(n);
  VectorXd R = Eigen::VectorXd::Zero(k);
  R(0) = 1;
  double Q = 1 / lambda;
  MatrixXd RQR = R * R.transpose() * Q;
  VectorXd a1 = Eigen::VectorXd::Zero(k);
  MatrixXd at = Eigen::MatrixXd::Zero(k, n + 1);
  MatrixXd P1 = Eigen::MatrixXd::Zero(k, k);
  MatrixXd Pt = Eigen::MatrixXd::Zero(k * k, n + 1);
  MatrixXd P1inf = Eigen::MatrixXd::Identity(k, k);
  MatrixXd Pinf = Eigen::MatrixXd::Zero(k * k, n + 1);
  Pinf.col(0) = Eigen::Map<Eigen::VectorXd>(P1inf.data(), k * k);

  // forward
  int d = 0;
  int rankp = k;
  double vt_b = 0.0;
  double Ft_b = 0.0;
  double Finf_b = 0.0;
  VectorXd vt = Eigen::VectorXd::Zero(n);
  VectorXd Ft = Eigen::VectorXd::Zero(n);
  VectorXd Finf = Eigen::VectorXd::Zero(n);
  MatrixXd Kt = Eigen::MatrixXd::Zero(k, n);
  MatrixXd Kinf = Eigen::MatrixXd::Zero(k, n);
  VectorXd Kt_b = Eigen::VectorXd::Zero(k);
  VectorXd Kinf_b = Eigen::VectorXd::Zero(k);
  VectorXd c_sub = Eigen::VectorXd::Zero(k);

  s = Dseq.coeff(0, k);
  for (int j = 0; j < k; j++) {
    A(0, j) = -Dseq.coeff(0, k - j - 1) / s;
  }
  while (rankp > 0 && d < n) {
    Z(0) = wsqrt(d);
    df1step(yw(d), c_sub, Z, H(d), A, RQR / pow(s, 2), a1, P1, P1inf, rankp,
            vt_b, Ft_b, Finf_b, Kt_b, Kinf_b);
    at.col(d + 1) = a1;
    vt(d) = vt_b;
    Ft(d) = Ft_b;
    Finf(d) = Finf_b;
    Kt.col(d) = Kt_b;
    Kinf.col(d) = Kinf_b;
    Pt.col(d + 1) = Eigen::Map<Eigen::VectorXd>(P1.data(), k * k);
    Pinf.col(d + 1) = Eigen::Map<Eigen::VectorXd>(P1inf.data(), k * k);
    d++;
  }

  for (int i = d; i < n; i++) {
    Z(0) = wsqrt(i);  // Z_1 := w_i
    ZZ(0, 0) = weights(i);
    s = Dseq.coeff(i - d, i - d + k);
    for (int j = 0; j < k; j++) {
      A(0, j) = -Dseq.coeff(i - d, i - d + k - j - 1) / s;
    }
    c_sub(0) = c(i - d);
    f1step(yw(i), c_sub, Z, ZZ, H(i), A, RQR / pow(s, 2), a1, P1, vt_b, Ft_b,
           Kt_b);
    vt(i) = vt_b;
    Ft(i) = Ft_b;
    Kt.col(i) = Kt_b;
    at.col(i + 1) = a1;
    Pt.col(i + 1) = Eigen::Map<Eigen::VectorXd>(P1.data(), k * k);
  }

  // backward
  Eigen::VectorXd r = Eigen::VectorXd::Zero(k);
  Eigen::VectorXd r1 = Eigen::VectorXd::Zero(k);
  Eigen::VectorXd rtmp = Eigen::VectorXd::Zero(k);
  Eigen::MatrixXd L0 = Eigen::MatrixXd::Zero(k, k);
  Eigen::MatrixXd L1 = Eigen::MatrixXd::Zero(k, k);
  Eigen::MatrixXd Ptemp = Eigen::MatrixXd::Zero(k, k);

  for (int i = n - 1; i >= d; i--) {
    Z(0) = wsqrt(i);
    s = Dseq.coeff(i - d, i - d + k);
    for (int j = 0; j < k; j++) {
      A(0, j) = -Dseq.coeff(i - d, i - d + k - j - 1) / s;
    }
    // a{i|n} =  a_{i|i} - P_{i|i} * \hat{r}_i, i = d+1, ..., n. \hat{r}_n = 0
    P1 = Eigen::Map<Eigen::MatrixXd>(Pt.col(i + 1).data(), k, k);
    theta(i) = at.col(i + 1)(0) - P1.row(0) * r;

    L0 = Kt.col(i) * Z / Ft(i);
    r1 = -Z.transpose() * vt(i) / Ft(i) + r - L0.transpose() * r;  //\tilde{r}_i
    r = A.transpose() * r1;  // \hat{r}_i-1 = A^T * \tilde{r}_i
  }

  s = Dseq.coeff(0, k);
  for (int j = 0; j < k; j++) {
    A(0, j) = -Dseq.coeff(0, k - j - 1) / s;
  }
  for (int i = d - 1; i >= 0; i--) {
    Z(0) = wsqrt(i);
    ZZ(0, 0) = weights(i);
    P1 = Eigen::Map<Eigen::MatrixXd>(Pt.col(i + 1).data(), k, k);
    P1inf = Eigen::Map<Eigen::MatrixXd>(Pinf.col(i + 1).data(), k, k);
    a1 = at.col(i + 1);
    theta(i) = a1(0) - P1.row(0) * r - P1inf.row(0) * r1;

    if (Finf(i) > 0) {
      L0 = Kinf.col(i) * Z / Finf(i);
      L1 = Kinf.col(i) * Z * Ft(i) / pow(Finf(i), 2);
      L1 -= Kt.col(i) * Z / Finf(i);
      rtmp = Z.transpose() * vt(i) / Finf(i) + r1 - L0.transpose() * r1 +
             L1.transpose() * r;
      r1 = rtmp;
      rtmp = r - L0.transpose() * r;
      r = A.transpose() * rtmp;
    } else {
      L1 = Kt.col(i) * Z / Ft(i);
      rtmp = Z.transpose() * vt(i) / Ft(i) + r - L1.transpose() * r;
      r = rtmp;
      rtmp = r1 - L1.transpose() * r1;
      r1 = A.transpose() * rtmp;
    }
  }
}

// [[Rcpp::export]]
Eigen::VectorXd kftf_cpp_test(Eigen::VectorXd y,
                              int k,
                              Eigen::VectorXd weights,
                              Eigen::VectorXd x,
                              Eigen::VectorXd c,
                              double lambda) {
  VectorXd theta(y.size());
  kftfcpp(y, k, weights, x, c, lambda, theta);

  return theta;
}

void kftf_expA(const Eigen::VectorXd& y,
               int k,
               const Eigen::VectorXd& weights,
               const Eigen::VectorXd& x,
               const Eigen::VectorXd& c,
               double lambda,
               Eigen::VectorXd& theta) {
  VectorXd wsqrt = weights.array().sqrt();
  VectorXd yw = y.array() * wsqrt.array();
  int n = y.size();

  // define transition matrix A
  MatrixXd A = Eigen::MatrixXd::Zero(k, k);
  NumericVector xd(x.data(), x.data() + x.size());
  Eigen::SparseMatrix<double> Dseq =
      dspline::rcpp_b_mat(k, xd, false, Rcpp::seq(0, n - k - 1), true);
  // get_Dtil(k, xd);
  // equiv: dspline::rcpp_b_mat(k, xd, false, Rcpp::seq(0, n - k - 1), true);
  // equiv: dspline::rcpp_b_mat(k, xd, false, Rcpp::seq(k, n - 1), false);
  for (int i = 0; i < k - 1; i++) {
    A(i + 1, i) = 1;
  }
  double s = -1;

  RowVectorXd Z = Eigen::RowVectorXd::Zero(k);
  MatrixXd ZZ = Eigen::MatrixXd::Zero(k, k);
  VectorXd H = Eigen::VectorXd::Ones(n);
  VectorXd R = Eigen::VectorXd::Zero(k);
  R(0) = 1;
  double Q = 1 / lambda;
  MatrixXd RQR = R * R.transpose() * Q;
  VectorXd a1 = Eigen::VectorXd::Zero(k);
  MatrixXd at = Eigen::MatrixXd::Zero(k, n + 1);
  MatrixXd P1 = Eigen::MatrixXd::Zero(k, k);
  MatrixXd Pt = Eigen::MatrixXd::Zero(k * k, n + 1);
  MatrixXd P1inf = Eigen::MatrixXd::Identity(k, k);
  MatrixXd Pinf = Eigen::MatrixXd::Zero(k * k, n + 1);
  Pinf.col(0) = Eigen::Map<Eigen::VectorXd>(P1inf.data(), k * k);

  // forward
  int d = 0;
  int rankp = k;
  double vt_b = 0.0;
  double Ft_b = 0.0;
  double Finf_b = 0.0;
  VectorXd vt = Eigen::VectorXd::Zero(n);
  VectorXd Ft = Eigen::VectorXd::Zero(n);
  VectorXd Finf = Eigen::VectorXd::Zero(n);
  MatrixXd Kt = Eigen::MatrixXd::Zero(k, n);
  MatrixXd Kinf = Eigen::MatrixXd::Zero(k, n);
  VectorXd Kt_b = Eigen::VectorXd::Zero(k);
  VectorXd Kinf_b = Eigen::VectorXd::Zero(k);
  VectorXd c_sub = Eigen::VectorXd::Zero(k);

  s = Dseq.coeff(0, k);
  for (int j = 0; j < k; j++) {
    A(0, j) = -Dseq.coeff(0, k - j - 1) / s;
  }
  while (rankp > 0 && d < n) {
    Z(0) = wsqrt(d);
    df1step(yw(d), c_sub, Z, H(d), A, RQR / pow(s, 2), a1, P1, P1inf, rankp,
            vt_b, Ft_b, Finf_b, Kt_b, Kinf_b);
    at.col(d + 1) = a1;
    vt(d) = vt_b;
    Ft(d) = Ft_b;
    Finf(d) = Finf_b;
    Kt.col(d) = Kt_b;
    Kinf.col(d) = Kinf_b;
    Pt.col(d + 1) = Eigen::Map<Eigen::VectorXd>(P1.data(), k * k);
    Pinf.col(d + 1) = Eigen::Map<Eigen::VectorXd>(P1inf.data(), k * k);
    d++;
  }

  for (int i = d; i < n; i++) {
    Z(0) = wsqrt(i);  // Z_1 := w_i
    ZZ(0, 0) = weights(i);
    s = Dseq.coeff(i - d, i - d + k);
    for (int j = 0; j < k; j++) {
      A(0, j) = -Dseq.coeff(i - d, i - d + k - j - 1) / s;
    }
    c_sub(0) = c(i - d);
    f1step(yw(i), c_sub, Z, ZZ, H(i), A, RQR / pow(s, 2), a1, P1, vt_b, Ft_b,
           Kt_b);
    vt(i) = vt_b;
    Ft(i) = Ft_b;
    Kt.col(i) = Kt_b;
    at.col(i + 1) = a1;
    Pt.col(i + 1) = Eigen::Map<Eigen::VectorXd>(P1.data(), k * k);
  }

  // backward
  Eigen::VectorXd r = Eigen::VectorXd::Zero(k);
  Eigen::VectorXd r1 = Eigen::VectorXd::Zero(k);
  Eigen::VectorXd rtmp = Eigen::VectorXd::Zero(k);
  Eigen::MatrixXd L0 = Eigen::MatrixXd::Zero(k, k);
  Eigen::MatrixXd L1 = Eigen::MatrixXd::Zero(k, k);
  Eigen::MatrixXd Ptemp = Eigen::MatrixXd::Zero(k, k);

  for (int i = n - 1; i >= d; i--) {
    Z(0) = wsqrt(i);
    s = Dseq.coeff(i - d, i - d + k);
    for (int j = 0; j < k; j++) {
      A(0, j) = -Dseq.coeff(i - d, i - d + k - j - 1) / s;
    }
    // a{i|n} =  a_{i|i} - P_{i|i} * \hat{r}_i, i = d+1, ..., n. \hat{r}_n = 0
    P1 = Eigen::Map<Eigen::MatrixXd>(Pt.col(i + 1).data(), k, k);
    theta(i) = at.col(i + 1)(0) - P1.row(0) * r;

    L0 = Kt.col(i) * Z / Ft(i);
    r1 = -Z.transpose() * vt(i) / Ft(i) + r - L0.transpose() * r;  //\tilde{r}_i
    r = A.transpose() * r1;  // \hat{r}_i-1 = A^T * \tilde{r}_i
  }

  s = Dseq.coeff(0, k);
  for (int j = 0; j < k; j++) {
    A(0, j) = -Dseq.coeff(0, k - j - 1) / s;
  }
  for (int i = d - 1; i >= 0; i--) {
    Z(0) = wsqrt(i);
    ZZ(0, 0) = weights(i);
    P1 = Eigen::Map<Eigen::MatrixXd>(Pt.col(i + 1).data(), k, k);
    P1inf = Eigen::Map<Eigen::MatrixXd>(Pinf.col(i + 1).data(), k, k);
    a1 = at.col(i + 1);
    theta(i) = a1(0) - P1.row(0) * r - P1inf.row(0) * r1;

    if (Finf(i) > 0) {
      L0 = Kinf.col(i) * Z / Finf(i);
      L1 = Kinf.col(i) * Z * Ft(i) / pow(Finf(i), 2);
      L1 -= Kt.col(i) * Z / Finf(i);
      rtmp = Z.transpose() * vt(i) / Finf(i) + r1 - L0.transpose() * r1 +
             L1.transpose() * r;
      r1 = rtmp;
      rtmp = r - L0.transpose() * r;
      r = A.transpose() * rtmp;
    } else {
      L1 = Kt.col(i) * Z / Ft(i);
      rtmp = Z.transpose() * vt(i) / Ft(i) + r - L1.transpose() * r;
      r = rtmp;
      rtmp = r1 - L1.transpose() * r1;
      r1 = A.transpose() * rtmp;
    }
  }
}

// [[Rcpp::export]]
Eigen::VectorXd kftf_expA_test(Eigen::VectorXd y,
                               int k,
                               Eigen::VectorXd weights,
                               Eigen::VectorXd x,
                               Eigen::VectorXd c,
                               double lambda) {
  VectorXd theta(y.size());
  kftf_expA(y, k, weights, x, c, lambda, theta);

  return theta;
}
