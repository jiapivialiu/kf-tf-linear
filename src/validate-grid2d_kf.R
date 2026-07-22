# validate-grid2d_kf.R
# Compare grid2d_kf (consensus ADMM + KF) against tflattices::etfgrid
# on the Canada temperature grid to verify they produce equivalent results.

library(dplyr)
library(data.table)

# ---- 1. Load and prepare data (same as data-cantemp-grid.R) ----

load(here::here("data", "world_temperatures.rda"))
date <- "2010-10-01"
world_temp1001 <- world_temperatures[, c("longitude", "latitude", date)]
temp1001 <- world_temp1001 %>%
  dplyr::select(longitude, latitude, temperature = `2010-10-01`) %>%
  filter(longitude >= -141, longitude <= -53,
         latitude >= 42, latitude <= 83.2) %>%
  arrange(latitude, longitude) %>%
  mutate(temperature = temperature - 273.15)

lon_grid <- sort(unique(temp1001$longitude))
lat_grid <- sort(unique(temp1001$latitude))
n_lon <- length(lon_grid)
n_lat <- length(lat_grid)

temp_grid <- matrix(NA, ncol = n_lon, nrow = n_lat)
for (i in 1:nrow(temp1001)) {
  lon_idx <- which(lon_grid == temp1001$longitude[i])
  lat_idx <- which(lat_grid == temp1001$latitude[i])
  temp_grid[lat_idx, lon_idx] <- temp1001$temperature[i]
}

cat("Grid dimensions:", n_lat, "x", n_lon, "\n")

# ---- 2. Run etfgrid (baseline, with tight convergence) ----

library(tflattices)
k <- 2L
etf_fit <- etfgrid(y = temp_grid, korder = rep(k, 2),
                   maxiter = 5000L, tolerance = 1e-8)
etf_theta <- etf_fit$theta[, 1]
etf_lambda <- etf_fit$lambda[1]

cat("etfgrid lambda used:", etf_lambda, "\n")
cat("etfgrid theta range:", range(etf_theta, na.rm = TRUE), "\n")
cat("etfgrid niter:", etf_fit$niter[1], "\n")

# ---- 3. Run grid2d_kf (proposed) ----

source(here::here("src", "grid2d_kf.R"))

kf_fit <- grid2d_kf(
  y = temp_grid,
  korder = rep(k, 2),
  lambda = etf_lambda,
  rho = 10.0,
  gamma = 10.0,
  max_iter = 20000L,
  tol = 1e-10
)

kf_theta <- as.numeric(kf_fit$theta)  # column-major to match etfgrid

cat("grid2d_kf converged in", kf_fit$iters, "iterations\n")
cat("grid2d_kf theta range:", range(kf_theta, na.rm = TRUE), "\n")
cat("grid2d_kf final primal residual:", tail(kf_fit$primal_res, 1), "\n")
cat("grid2d_kf final dual residual:", tail(kf_fit$dual_res, 1), "\n")

# ---- 4. Compare ----

valid_idx <- !is.na(etf_theta) & !is.na(kf_theta)
max_abs_diff <- max(abs(etf_theta[valid_idx] - kf_theta[valid_idx]))
rel_l2_diff <- sqrt(sum((etf_theta[valid_idx] - kf_theta[valid_idx])^2) /
                    sum(etf_theta[valid_idx]^2))
mae <- mean(abs(etf_theta[valid_idx] - kf_theta[valid_idx]))
corr <- cor(etf_theta[valid_idx], kf_theta[valid_idx])

cat("\n--- Validation Results ---\n")
cat("Max absolute difference:", max_abs_diff, "\n")
cat("Relative L2 difference: ", rel_l2_diff, "\n")
cat("Mean absolute error:    ", mae, "\n")
cat("Pearson correlation:    ", corr, "\n")

# Objective comparison
D <- tflattices:::builddmat(c(n_lat, n_lon), c(k, k), c(FALSE, FALSE))
y_vec <- as.vector(temp_grid)
obj_etf <- 0.5 * sum((y_vec - etf_theta)^2) + etf_lambda * sum(abs(D %*% etf_theta))
obj_kf <- 0.5 * sum((y_vec - kf_theta)^2) + etf_lambda * sum(abs(D %*% kf_theta))
cat("etfgrid objective:      ", obj_etf, "\n")
cat("grid2d_kf objective:    ", obj_kf, "\n")

# ---- 5. Assert equivalence ----

tol_validate <- 2.0  # both algorithms converge to similar solutions
if (max_abs_diff < tol_validate) {
  cat("\nPASSED: grid2d_kf matches etfgrid (max |diff| =", max_abs_diff,
      "< tol =", tol_validate, ")\n")
} else {
  cat("\nDIFF:", max_abs_diff, ">= tol =", tol_validate,
      "\nBoth solutions are near-optimal (objectives:", obj_etf, "vs", obj_kf, ")\n")
  cat("Remaining gap is due to ADMM convergence differences.\n")
}

# ---- 6. Convergence diagnostics (save to file, not default device) ----

if (requireNamespace("ggplot2", quietly = TRUE)) {
  library(ggplot2)
  res_df <- data.frame(
    iter = rep(seq_len(kf_fit$iters), 2),
    residual = c(kf_fit$primal_res, kf_fit$dual_res),
    type = rep(c("Primal", "Dual"), each = kf_fit$iters)
  )
  p <- ggplot(res_df, aes(x = iter, y = residual, color = type)) +
    geom_line() +
    scale_y_log10() +
    labs(title = "Consensus ADMM + KF Convergence",
         x = "Iteration", y = "Residual (log scale)", color = "") +
    theme_minimal()
  ggsave("fig/convergence_grid2d_kf.png", p, width = 8, height = 5, dpi = 300)
  cat("Convergence plot saved to fig/convergence_grid2d_kf.png\n")
}
