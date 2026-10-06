# data-cantemp-grid_kf.R
# Spatial temperature analysis using consensus ADMM + Kalman filter.
# Produces Figure 6 in fig/can-temp-grid-kf.png.

library(ggplot2)
library(dplyr)
library(maps)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(viridis)
library(data.table)

date <- "2010-10-01"

# Load the temperature at 2010-10-01 in Canada
load("data/world_temperatures.rda")
world_temp1001 <- world_temperatures[, c("longitude", "latitude", date)]

# Select data for Canada region
temp1001 <- world_temp1001 %>%
  dplyr::select(longitude, latitude, temperature = `2010-10-01`) %>%
  filter(longitude >= -141, longitude <= -53,
         latitude >= 42, latitude <= 83.2)
temp1001 <- temp1001 %>%
  arrange(latitude, longitude) %>%
  mutate(temperature = temperature - 273.15)

# Get world map and filter for Canada
world <- map_data("world")
canada_map <- world %>% filter(region == "Canada")

# Fit TF estimates using consensus ADMM with Kalman filter
source(here::here("src", "grid2d_kf.R"))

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

# Fit using grid2d_kf
k <- 2L
kf_fit <- grid2d_kf(y = temp_grid, korder = rep(k, 2), lambda = 25.48,
                    rho = 10.0, gamma = 10.0,
                    max_iter = 20000L, tol = 1e-10)

cat("grid2d_kf completed", kf_fit$iters, "iterations\n")

# Map smoothed values back to coordinates
temp_res_kf <- temp1001
temp_res_kf$smoothed_temperature <- NA_real_
for (i in 1:nrow(temp_res_kf)) {
  lon_idx <- which(lon_grid == temp_res_kf$longitude[i])
  lat_idx <- which(lat_grid == temp_res_kf$latitude[i])
  temp_res_kf$smoothed_temperature[i] <- kf_fit$theta[lat_idx, lon_idx]
}

# Visualize the smoothed temperature estimates (KF version)
p_temperature <- ggplot() +
  geom_tile(data = temp_res_kf,
              aes(x = longitude, y = latitude, fill = smoothed_temperature),
              alpha = 0.8) +
  geom_polygon(data = canada_map,
               aes(x = long, y = lat, group = group),
               fill = NA, color = "black", linewidth = 0.2, alpha = 0.7) +
  scale_fill_viridis_c(name = "Temperature (°C)", option = "plasma",
                      limits = c(-21.1, 17.04),
                      oob = scales::squish) +
  theme_void() +
  coord_map(projection = 'lambert', parameters = c(49, 77)) +
  labs(x = "Longitude", y = "Latitude") +
  theme(
    panel.background = element_rect(fill = "white"),
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom",
    legend.key.width = unit(3, "picas")
  )

stopifnot(
  all(is.finite(kf_fit$theta)),
  identical(dim(kf_fit$theta), dim(temp_grid))
)
final_primal_residual <- tail(kf_fit$primal_res, 1)
final_dual_residual <- tail(kf_fit$dual_res, 1)
cat("Final primal residual:", final_primal_residual, "\n")
cat("Final dual residual:", final_dual_residual, "\n")
stopifnot(
  is.finite(final_primal_residual),
  is.finite(final_dual_residual),
  final_primal_residual < 1e-4,
  final_dual_residual < 1e-4
)

out_png <- Sys.getenv(
  "FIGURE_OUTPUT",
  unset = here::here("fig", "can-temp-grid-kf.png")
)
dir.create(dirname(out_png), recursive = TRUE, showWarnings = FALSE)
ggsave(out_png, plot = p_temperature, width = 8, height = 6,
       dpi = 300, bg = "white")
cat("Saved to", normalizePath(out_png), "\n")
