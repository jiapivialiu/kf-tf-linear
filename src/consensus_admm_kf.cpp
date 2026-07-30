// consensus_admm_kf.cpp
// Consensus ADMM with Kalman Filter for 2D grid trend filtering.
// Compile with: Rcpp::sourceCpp("src/consensus_admm_kf.cpp")
//
// Implements Algorithm 4 (Consensus ADMM on paths) from the manuscript,
// using the diffuse Kalman filter-smoother (Algorithm 1) to solve each
// pathwise z-subproblem, for the objective:
//   argmin_{theta} (1/2)||y - theta||^2 + lambda * sum_j ||D^{(k+1)} theta_j||_1
// on a 2D grid with row and column paths.
//
// ---- Function provenance ----
//
// From glmgen/trendfilter (linearsystem.cpp, kf_utils.cpp):
//   computePtemp  — in-place A*P*A^T via companion-matrix structure
//   f1step        — standard forward Kalman filter step
//   df1step       — diffuse forward Kalman filter step
//   kf_solve      — full KF forward-backward solve (diffuse init + MBF smoother)
//
// Divided-difference utilities (standard, convention follows glmgen):
//   dd_band       — binomial coefficients for D^{(k)}
//   Dkv / Dktv    — D^{(k)} * v and D^{(k)T} * v
//
// Original to this paper:
//   soft_threshold      — proximal operator for L1 norm
//   consensus_admm_grid — Algorithm 4 (consensus ADMM on 2D grid paths)

// [[Rcpp::depends(RcppEigen)]]

#include <Rcpp.h>
#include <RcppEigen.h>
#include <vector>
#include <cmath>
#include <algorithm>

using Eigen::VectorXd;
using Eigen::MatrixXd;
using Eigen::ArrayXd;

// ============================================================================
// 1. Divided difference utilities
// ============================================================================

// Compute entries of the k-th order divided difference matrix D^{(k)}
// for equally spaced design points. Returns the (k+1) nonzero entries
// per row (binomial coefficients with alternating signs).
static VectorXd dd_band(int k) {
  VectorXd band(k + 1);
  band(0) = 1.0;
  for (int i = 1; i <= k; i++) {
    band(i) = -band(i - 1) * (k + 1 - i) / i;
  }
  return band;
}

// Compute D^{(k)} * v for equally spaced design, where D^{(k)} is (n-k) x n.
static VectorXd Dkv(const VectorXd& v, int k) {
  int n = v.size();
  int m = n - k;
  if (m <= 0) return VectorXd::Zero(0);
  VectorXd band = dd_band(k);
  VectorXd result(m);
  for (int i = 0; i < m; i++) {
    double s = 0.0;
    for (int j = 0; j <= k; j++) {
      s += band(j) * v(i + j);
    }
    result(i) = s;
  }
  return result;
}

// Compute D^{(k)T} * v for equally spaced design, where D^{(k)T} is n x (n-k).
static VectorXd Dktv(const VectorXd& v, int k, int n) {
  int m = v.size(); // should be n - k
  VectorXd band = dd_band(k);
  VectorXd result = VectorXd::Zero(n);
  for (int i = 0; i < m; i++) {
    for (int j = 0; j <= k; j++) {
      result(i + j) += band(j) * v(i);
    }
  }
  return result;
}

// ============================================================================
// 2. Kalman filter solver
//    Solves: (diag(w) + rho * D^{(k)T} D^{(k)}) theta = diag(w) * y + rho * D^{(k)T} * c
//    Ported from glmgen/trendfilter (linearsystem.cpp, kf_utils.cpp).
// ============================================================================

// In-place computation of A * P * A^T exploiting companion-matrix structure.
static MatrixXd computePtemp(const MatrixXd& A, MatrixXd P) {
  int k = P.rows();
  Eigen::RowVectorXd temp = A.row(0) * P;
  double var = (temp * A.row(0).transpose())(0);
  P.block(1, 1, k - 1, k - 1).reverse() = P.block(0, 0, k - 1, k - 1).reverse();
  P(0, 0) = var;
  Eigen::RowVectorXd temp_short = temp.head(k - 1);
  P.block(0, 1, 1, k - 1) = temp_short;
  P.block(1, 0, k - 1, 1) = temp_short.transpose();
  return P;
}

// Standard forward Kalman filter step (t > k).
static void f1step(double y, double c_val, double H,
                   const MatrixXd& A, double RQR,
                   VectorXd& a, MatrixXd& P,
                   double& vt, double& Ft, VectorXd& Kt) {
  int k = a.size();
  VectorXd a_temp = A * a;
  a_temp(0) += c_val;
  MatrixXd Ptemp = computePtemp(A, P);
  Ptemp(0, 0) += RQR;

  vt = y - a_temp(0);
  Ft = Ptemp(0, 0) + H;
  Kt = Ptemp.col(0);
  a = a_temp + Kt * vt / Ft;
  P = Ptemp - Kt * Ptemp.row(0) / Ft;

  // Symmetrize
  P = (P + P.transpose()) / 2.0;

  // Zero out tiny entries
  for (int i = 0; i < k; i++) {
    for (int j = 0; j <= i; j++) {
      if (std::abs(P(i, j)) < 1e-30) {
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

// Diffuse forward Kalman filter step (t <= k).
static void df1step(double y, double H, const MatrixXd& A, double RQR,
                    VectorXd& a, MatrixXd& P, MatrixXd& Pinf, int& rankp,
                    double& vt, double& Ft, double& Finf,
                    VectorXd& Kt, VectorXd& Kinf) {
  double tol = std::sqrt(std::numeric_limits<double>::epsilon());
  int k = a.size();

  a = A * a;
  P = computePtemp(A, P);
  P(0, 0) += RQR;
  Pinf = computePtemp(A, Pinf);

  vt = y - a(0);
  Kt = P.col(0);
  Ft = Kt(0) + H;
  Kinf = Pinf.col(0);
  Finf = Kinf(0);

  if (Finf > tol) {
    a += vt * Kinf / Finf;
    P += Ft * Kinf * Kinf.transpose() / (Finf * Finf);
    P -= Kt * Kinf.transpose() / Finf + Kinf * Kt.transpose() / Finf;
    Pinf -= Kinf * Kinf.transpose() / Finf;
    rankp--;
  } else {
    Finf = 0;
    if (Ft > tol) {
      a += vt * Kt / Ft;
      P -= Kt * Kt.transpose() / Ft;
    }
  }
  if (Ft < tol) Ft = 0;

  // Symmetrize
  P = (P + P.transpose()) / 2.0;
  Pinf = (Pinf + Pinf.transpose()) / 2.0;

  for (int i = 0; i < k; i++) {
    if (P(i, i) < 0) { P.row(i).setZero(); P.col(i).setZero(); }
    if (Pinf(i, i) < 0) { Pinf.row(i).setZero(); Pinf.col(i).setZero(); }
  }
}

// Full KF solve for a single 1D path:
//   (diag(w) + rho * Dk^T Dk) z = diag(w) * ytilde + rho * Dk^T * c
// where Dk = D^{(k)} for equally spaced design.
// Returns z (length n).
static VectorXd kf_solve(const VectorXd& ytilde, const VectorXd& w,
                          const VectorXd& c, int k, double rho) {
  int n = ytilde.size();
  if (n <= k) return ytilde; // degenerate: no penalty rows

  // Build transition matrix T (companion form for equispaced D^{(k)})
  VectorXd band = dd_band(k);
  MatrixXd T = MatrixXd::Zero(k, k);
  if (k > 1)
    T.block(1, 0, k - 1, k - 1).setIdentity();
  // First row: -band(0..k-1) / band(k)
  double s = band(k); // the rightmost entry
  for (int j = 0; j < k; j++) {
    T(0, j) = -band(k - 1 - j) / s;
  }

  double RQR = 1.0 / (s * s * rho);

  // Storage for forward pass
  MatrixXd at = MatrixXd::Zero(k, n + 1);
  std::vector<MatrixXd> Pt(n + 1, MatrixXd::Zero(k, k));
  std::vector<MatrixXd> Pinf_store(n + 1, MatrixXd::Zero(k, k));

  VectorXd vt_vec = VectorXd::Zero(n);
  VectorXd Ft_vec = VectorXd::Zero(n);
  VectorXd Finf_vec = VectorXd::Zero(n);
  MatrixXd Kt_mat = MatrixXd::Zero(k, n);
  MatrixXd Kinf_mat = MatrixXd::Zero(k, n);

  // Init
  VectorXd a1 = VectorXd::Zero(k);
  MatrixXd P1 = MatrixXd::Zero(k, k);
  MatrixXd P1inf = MatrixXd::Identity(k, k);
  Pinf_store[0] = P1inf;

  int rankp = k;
  int d = 0; // end of diffuse phase
  double vt_b, Ft_b, Finf_b;
  VectorXd Kt_b(k), Kinf_b(k);

  // Diffuse phase (t = 0 .. until rankp == 0 or t == n)
  while (rankp > 0 && d < n) {
    double H = 1.0 / w(d);
    df1step(ytilde(d), H, T, RQR, a1, P1, P1inf, rankp,
            vt_b, Ft_b, Finf_b, Kt_b, Kinf_b);
    at.col(d + 1) = a1;
    Pt[d + 1] = P1;
    Pinf_store[d + 1] = P1inf;
    vt_vec(d) = vt_b;
    Ft_vec(d) = Ft_b;
    Finf_vec(d) = Finf_b;
    Kt_mat.col(d) = Kt_b;
    Kinf_mat.col(d) = Kinf_b;
    d++;
  }

  // Regular forward filter (t = d .. n-1)
  for (int i = d; i < n; i++) {
    double c_val = (i >= d && (i - d) < c.size()) ? c(i - d) / s : 0.0;
    double H = 1.0 / w(i);
    f1step(ytilde(i), c_val, H, T, RQR, a1, P1, vt_b, Ft_b, Kt_b);
    at.col(i + 1) = a1;
    Pt[i + 1] = P1;
    vt_vec(i) = vt_b;
    Ft_vec(i) = Ft_b;
    Kt_mat.col(i) = Kt_b;
  }

  // Backward MBF smoother: regular phase (t = n-1 .. d)
  VectorXd sol = VectorXd::Zero(n);
  VectorXd r = VectorXd::Zero(k);
  VectorXd r1_vec = VectorXd::Zero(k);
  VectorXd rtmp(k);
  MatrixXd L0 = MatrixXd::Zero(k, k);

  for (int i = n - 1; i >= d; i--) {
    MatrixXd Pi = Pt[i + 1];
    sol(i) = at.col(i + 1)(0) - Pi.row(0).dot(r);
    L0.col(0) = Kt_mat.col(i) / Ft_vec(i);
    rtmp = r - L0.transpose() * r;
    rtmp(0) -= vt_vec(i) / Ft_vec(i);
    r = T.transpose() * rtmp;
  }

  // Backward smoother: diffuse phase (t = d-1 .. 0)
  r1_vec = VectorXd::Zero(k);
  MatrixXd L1 = MatrixXd::Zero(k, k);

  for (int i = d - 1; i >= 0; i--) {
    MatrixXd Pi = Pt[i + 1];
    MatrixXd Pi_inf = Pinf_store[i + 1];
    sol(i) = at.col(i + 1)(0) - Pi.row(0).dot(r) - Pi_inf.row(0).dot(r1_vec);

    if (i > 0) {
      if (Finf_vec(i) > 0) {
        L0.col(0) = Kinf_mat.col(i) / Finf_vec(i);
        L1.col(0) = L0.col(0) * Ft_vec(i) / Finf_vec(i)
                   - Kt_mat.col(i) / Finf_vec(i);
        rtmp = r1_vec - L0.transpose() * r1_vec + L1.transpose() * r;
        rtmp(0) -= vt_vec(i) / Finf_vec(i);
        r1_vec = T.transpose() * rtmp;
        rtmp = r - L0.transpose() * r;
        r = T.transpose() * rtmp;
      } else {
        L1.col(0) = Kt_mat.col(i) / Ft_vec(i);
        rtmp = r - L1.transpose() * r;
        rtmp(0) -= vt_vec(i) / Ft_vec(i);
        r = T.transpose() * rtmp;
        rtmp = r1_vec - L1.transpose() * r1_vec;
        r1_vec = T.transpose() * rtmp;
      }
    }
  }

  return sol;
}

// ============================================================================
// 3. Soft thresholding (proximal of L1 norm)
//    S(x, lam) = sign(x) * max(|x| - lam, 0)
// ============================================================================

static VectorXd soft_threshold(const VectorXd& x, double lam) {
  int n = x.size();
  VectorXd result(n);
  for (int i = 0; i < n; i++) {
    if (x(i) > lam) result(i) = x(i) - lam;
    else if (x(i) < -lam) result(i) = x(i) + lam;
    else result(i) = 0.0;
  }
  return result;
}

// ============================================================================
// 4. Consensus ADMM for 2D grid trend filtering
// ============================================================================

// [[Rcpp::export]]
Rcpp::List consensus_admm_grid(
    Eigen::VectorXd y_vec,
    int n_row, int n_col,
    int k,
    double lambda_row,  // effective lambda for row paths (along columns)
    double lambda_col,  // effective lambda for column paths (along rows)
    double rho,
    double gamma,
    int max_iter,
    double tol) {

  int n = n_row * n_col;
  int J = n_row + n_col;
  int kk = k + 1; // ADMM split uses D^{(k+1)}: alpha = D^{(k+1)} z
  int n_alpha_row = n_col - kk; // alpha length per row path
  int n_alpha_col = n_row - kk; // alpha length per col path

  double w_node = 0.5; // each node in exactly 2 paths

  VectorXd theta = y_vec;

  std::vector<VectorXd> z(J), alpha(J), u(J), v(J);

  for (int j = 0; j < n_row; j++) {
    z[j] = VectorXd::Zero(n_col);
    for (int c = 0; c < n_col; c++) z[j](c) = y_vec(j * n_col + c);
    alpha[j] = VectorXd::Zero(std::max(n_alpha_row, 0));
    u[j] = VectorXd::Zero(std::max(n_alpha_row, 0));
    v[j] = VectorXd::Zero(n_col);
  }

  for (int j = 0; j < n_col; j++) {
    z[n_row + j] = VectorXd::Zero(n_row);
    for (int r = 0; r < n_row; r++) z[n_row + j](r) = y_vec(r * n_col + j);
    alpha[n_row + j] = VectorXd::Zero(std::max(n_alpha_col, 0));
    u[n_row + j] = VectorXd::Zero(std::max(n_alpha_col, 0));
    v[n_row + j] = VectorXd::Zero(n_row);
  }

  VectorXd primal_res_hist(max_iter);
  VectorXd dual_res_hist(max_iter);
  int iters = 0;

  for (int iter = 0; iter < max_iter; iter++) {
    iters = iter + 1;

    // ---- z-step: KF subproblem per path ----
    // (W_eff + rho * D^{(kk)T} D^{(kk)}) z = W_eff * ytilde + rho * D^{(kk)T} * c_adj
    // where W_eff = w_node + gamma,
    //       ytilde = (w_node * y + gamma * (S_j theta - v)) / W_eff,
    //       c_adj = alpha - u  (standard scaled ADMM)

    std::vector<VectorXd> z_old(J);
    for (int j = 0; j < J; j++) z_old[j] = z[j];

    for (int j = 0; j < n_row; j++) {
      int path_len = n_col;
      VectorXd y_path(path_len), Sj_theta(path_len);
      for (int c = 0; c < path_len; c++) {
        y_path(c) = y_vec(j * n_col + c);
        Sj_theta(c) = theta(j * n_col + c);
      }
      double w_eff = w_node + gamma;
      VectorXd w_vec = VectorXd::Constant(path_len, w_eff);
      VectorXd ytilde = (w_node * y_path + gamma * (Sj_theta - v[j])) / w_eff;
      VectorXd c_adj = alpha[j] - u[j];
      z[j] = kf_solve(ytilde, w_vec, c_adj, kk, rho);
    }

    for (int j = 0; j < n_col; j++) {
      int path_len = n_row;
      VectorXd y_path(path_len), Sj_theta(path_len);
      for (int r = 0; r < path_len; r++) {
        y_path(r) = y_vec(r * n_col + j);
        Sj_theta(r) = theta(r * n_col + j);
      }
      double w_eff = w_node + gamma;
      VectorXd w_vec = VectorXd::Constant(path_len, w_eff);
      VectorXd ytilde = (w_node * y_path + gamma * (Sj_theta - v[n_row + j])) / w_eff;
      VectorXd c_adj = alpha[n_row + j] - u[n_row + j];
      z[n_row + j] = kf_solve(ytilde, w_vec, c_adj, kk, rho);
    }

    // ---- alpha-step: soft-thresholding ----
    // alpha = S(D^{(kk)} z + u, lambda_j/rho)

    std::vector<VectorXd> alpha_old(J);
    for (int j = 0; j < J; j++) alpha_old[j] = alpha[j];

    for (int j = 0; j < J; j++) {
      double lam_j = (j < n_row) ? lambda_row : lambda_col;
      VectorXd Dz = Dkv(z[j], kk);
      alpha[j] = soft_threshold(Dz + u[j], lam_j / rho);
    }

    // ---- u-step: dual update ----
    for (int j = 0; j < J; j++) {
      VectorXd Dz = Dkv(z[j], kk);
      u[j] = u[j] + Dz - alpha[j];
    }

    // ---- theta-step: consensus average ----
    theta.setZero();
    for (int j = 0; j < n_row; j++) {
      for (int c = 0; c < n_col; c++) {
        theta(j * n_col + c) += z[j](c) + v[j](c);
      }
    }
    for (int j = 0; j < n_col; j++) {
      for (int r = 0; r < n_row; r++) {
        theta(r * n_col + j) += z[n_row + j](r) + v[n_row + j](r);
      }
    }
    theta *= w_node;

    // ---- v-step: dual update ----
    for (int j = 0; j < n_row; j++) {
      for (int c = 0; c < n_col; c++) {
        v[j](c) += z[j](c) - theta(j * n_col + c);
      }
    }
    for (int j = 0; j < n_col; j++) {
      for (int r = 0; r < n_row; r++) {
        v[n_row + j](r) += z[n_row + j](r) - theta(r * n_col + j);
      }
    }

    // ---- Convergence check ----
    double primal_res = 0.0, dual_res = 0.0;

    for (int j = 0; j < J; j++) {
      VectorXd Dz = Dkv(z[j], kk);
      primal_res += (Dz - alpha[j]).squaredNorm();
    }
    for (int j = 0; j < n_row; j++) {
      VectorXd Sj_theta(n_col);
      for (int c = 0; c < n_col; c++) Sj_theta(c) = theta(j * n_col + c);
      primal_res += (z[j] - Sj_theta).squaredNorm();
    }
    for (int j = 0; j < n_col; j++) {
      VectorXd Sj_theta(n_row);
      for (int r = 0; r < n_row; r++) Sj_theta(r) = theta(r * n_col + j);
      primal_res += (z[n_row + j] - Sj_theta).squaredNorm();
    }
    primal_res = std::sqrt(primal_res / n);

    for (int j = 0; j < J; j++) {
      int path_n = z[j].size();
      dual_res += rho * Dktv(alpha[j] - alpha_old[j], kk, path_n).squaredNorm();
      dual_res += gamma * (z[j] - z_old[j]).squaredNorm();
    }
    dual_res = std::sqrt(dual_res / n);

    primal_res_hist(iter) = primal_res;
    dual_res_hist(iter) = dual_res;

    if (primal_res < tol && dual_res < tol) break;
  }

  // Compute objective value
  double obj = 0.5 * (y_vec - theta).squaredNorm();
  for (int j = 0; j < n_row; j++) {
    VectorXd Sj_theta(n_col);
    for (int c = 0; c < n_col; c++) Sj_theta(c) = theta(j * n_col + c);
    VectorXd Dkp1 = Dkv(Sj_theta, k + 1);
    obj += lambda_row * Dkp1.lpNorm<1>();
  }
  for (int j = 0; j < n_col; j++) {
    VectorXd Sj_theta(n_row);
    for (int r = 0; r < n_row; r++) Sj_theta(r) = theta(r * n_col + j);
    VectorXd Dkp1 = Dkv(Sj_theta, k + 1);
    obj += lambda_col * Dkp1.lpNorm<1>();
  }

  return Rcpp::List::create(
    Rcpp::Named("theta") = theta,
    Rcpp::Named("objective") = obj,
    Rcpp::Named("primal_res") = primal_res_hist.head(iters),
    Rcpp::Named("dual_res") = dual_res_hist.head(iters),
    Rcpp::Named("iters") = iters
  );
}

// Test wrapper: expose kf_solve for unit testing
// Solves: (diag(w) + rho * D^{(k)T} D^{(k)}) z = diag(w) * y + rho * D^{(k)T} * c
// [[Rcpp::export]]
Eigen::VectorXd kf_solve_test(Eigen::VectorXd y, Eigen::VectorXd w,
                               Eigen::VectorXd c, int k, double rho) {
  return kf_solve(y, w, c, k, rho);
}
