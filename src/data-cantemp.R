# Install and load the `weathercan` package
#install.packages("weathercan", 
#                 repos = c("https://ropensci.r-universe.dev", 
#                           "https://cloud.r-project.org"))
library(weathercan)
library(tidyverse)
library(data.table)

head(stations())

############# temporal motivating example ################
# Get averaged daily temperature in 2024 at station "KAMLOOPS A" in BC
temp_data <- weather_dl(station_id = 51423,
                        start = "2024-01-01",
                        end = "2024-12-31",
                        interval = "day")
head(temp_data)

# Preprocess data
k <- 2
n <- nrow(temp_data)
x <- 1:n
idx <- is.na(temp_data$mean_temp)
# Drop missing values
x <- x[!idx]
temp_data <- temp_data[!idx,]
y <- temp_data$mean_temp
n <- length(y)
w <- rep(1/n,n)
mn <- numeric(n-k)

# Apply BW filter with an arbitrary tuning parameter solved by KF
lam <- 1
kf_est <- trendfilter:::linear_single_solve_test(2, y, w, x, lam, mn)
# Display the BW-filtered trend
data.table(temp_data, BW = kf_est) %>%
  ggplot() +
  geom_point(aes(x = date, y = mean_temp)) + 
  geom_line(aes(x = date, y = BW), col="orange") +
  labs(y = "Mean Daily Temperature (°C) at Station (KAMLOOPS A)", x="Date") +
  theme_bw() + 
  theme(legend.position="none")

# Set up tuning parameter grid
lam_max <- trendfilter:::get_lambda_max(x, y, w, k)
lam_seq <- exp(seq(log(lam_max), log(lam_max*1e-4), length.out=50))
lam_seq <- unique(round(lam_seq, 3))
kf_est_mat <- matrix(nrow=n, ncol=length(lam_seq))
# Apply BW filter with tuning parameter grid
for(i in 1:length(lam_seq)) {
  kf_est_mat[,i] <- trendfilter:::linear_single_solve_test(2, y, w, x, lam_seq[i], mn)
}
kf_est_mat <- as.data.table(kf_est_mat)
colnames(kf_est_mat) <- paste0("lam_", lam_seq)

# Figure 1: Plot the results
data.table(kf_est_mat, temp_data) %>%
  pivot_longer(
    cols = starts_with("lam_"),
    names_to = "lambda",
    values_to = "kf_est"
  ) %>%
  mutate(lambda = as.numeric(gsub("lam_", "", lambda))) %>%
  select(date, mean_temp, lambda, kf_est) %>%
  ggplot(aes(x = date)) + 
  geom_point(aes(y = mean_temp)) +
  geom_line(aes(y = kf_est, color = lambda, group = lambda), size = 1) +
  scale_color_continuous(low = "lightblue", high = "darkblue", guide = "none") +
  labs(y = "Mean Daily Temperature (°C) at Station (KAMLOOPS A)", x="Date") +
  theme_bw() + 
  theme(legend.position = "none")
ggsave(here::here("fig", "temp-motivating.pdf"), width = 10, height = 6)

######### spatio-temporal data example ###########
library(sf)

# Get all stations
stations <- stations()

# Filter for active stations or specific province if needed
stations_canada <- stations %>%
  filter(prov == "ON")  # for Ontario, for example
head(stations_canada)

stations_sf <- st_as_sf(stations_canada, coords = c("lon", "lat"), crs = 4326)

# Get spatial grid using longitudes and latitudes
lon_min <- min(stations$lon)
lon_max <- max(stations$lon)
lat_min <- min(stations$lat)
lat_max <- max(stations$lat)
stations <- data.frame(
  station_id = c(1,2,3),
  lon = c(-123.1, -79.4, -106.7),
  lat = c(49.3, 43.7, 52.1)
)


# Define grid resolution (degrees)
res <- 1  # 1 degree resolution

# Create grid points
grid_points <- expand.grid(
  lon = seq(lon_min, lon_max, by = res),
  lat = seq(lat_min, lat_max, by = res)
)

head(grid_points)

library(sf)

grid_sf <- st_as_sf(grid_points, coords = c("lon", "lat"), crs = 4326)
grid_sf

library(raster)

r <- raster(
  xmn = lon_min, xmx = lon_max,
  ymn = lat_min, ymx = lat_max,
  resolution = res,
  crs = "+proj=longlat +datum=WGS84"
)

# Convert raster cells to points
grid_raster_points <- rasterToPoints(r, spatial = TRUE)
grid_raster_sf <- st_as_sf(grid_raster_points)


# Figure 7

