# Install and load the weathercan package
#install.packages("weathercan", 
#                 repos = c("https://ropensci.r-universe.dev", 
#                           "https://cloud.r-project.org"))
library(weathercan)
library(tidyverse)
library(data.table)
#head(stations())

############# univarite example ################
temp_data <- weather_dl(station_id = 51423,
                        start = "2024-01-01",
                        end = "2024-12-31",
                        interval = "day")
temp_data # "KAMLOOPS A" at BC
# BW filter
k <- 2
n <- nrow(temp_data)
x <- 1:n
y <- temp_data$mean_temp
x <- x[!is.na(y)]
y <- y[!is.na(y)]
n <- length(y)
w <- rep(1/n,n)
mn <- numeric(n-k)
lam <- 1
kf_est <- trendfilter:::linear_single_solve_test(2, y, w, x, lam, mn)

# grid lambda
lam_max <- trendfilter:::get_lambda_max(x, y, w, k)
lam_seq <- exp(seq(log(lam_max), log(lam_max*1e-4), length.out=50))
kf_est_mat <- matrix(nrow=n, ncol=50)
for(i in 1:50) {
  kf_est_mat[,i] <- trendfilter:::linear_single_solve_test(2, y, w, x, lam_seq[i], mn)
}
kf_est_mat <- as.data.table(kf_est_mat)
colnames(kf_est_mat) <- 
# Plot the results
kf_est_mat %>%
  ggplot(aes(temp_data$date,))

data.table(temp_data, BW = kf_est) %>%
  ggplot() +
  geom_point(aes(x = date, y = mean_temp)) + 
  geom_line(aes(x = date, y = BW), col="orange") +
  labs(y = "Mean Daily Temperature (°C) at Station (KAMLOOPS A)", x="Date") +
  theme_bw() + 
  theme(legend.position="none")

######### spatio-temporal ###########
library(weathercan)
library(sf)
library(dplyr)

# Get all stations
stations <- stations()

# Filter for active stations or specific province if needed
stations_canada <- stations %>%
  filter(prov == "ON")  # for Ontario, for example

stations_sf <- st_as_sf(stations_canada, coords = c("lon", "lat"), crs = 4326)
stations <- stations()
sstations_sf


# Preview
head(stations_canada)

stations <- data.frame(
  station_id = c(1,2,3),
  lon = c(-123.1, -79.4, -106.7),
  lat = c(49.3, 43.7, 52.1)
)

# Get the bounding box
lon_min <- min(stations$lon)
lon_max <- max(stations$lon)
lat_min <- min(stations$lat)
lat_max <- max(stations$lat)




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



