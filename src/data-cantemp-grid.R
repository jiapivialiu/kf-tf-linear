# Load required libraries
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
  mutate(temperature = temperature - 273.15) # transform to Celsius

# Set Canada boundaries
CANADA_BOUNDS <- list(
  lon_min = -141.0,  # Western boundary (Yukon-Alaska border)
  lon_max = -52.6,   # Eastern boundary (Newfoundland)
  lat_min = 41.7,    # Southern boundary (Point Pelee, Ontario)
  lat_max = 83.1     # Northern boundary (Cape Columbia, Ellesmere Island)
)

# Get world map and filter for Canada
world <- map_data("world")
canada_map <- world %>% filter(region == "Canada")

# Draw the data figure
ggplot() +
  # Add temperature raster
  geom_raster(data = temp1001,
              aes(x = longitude, y = latitude, fill = temperature),
              alpha = 0.8) +
  # Add Canada borders
  geom_polygon(data = canada_map,
               aes(x = long, y = lat, group = group),
               fill = NA, color = "black", linewidth = 0.2, alpha = 0.7) +
  # Color scale
  scale_fill_viridis_c(name = "Temperature\n(°C)", option = "plasma") +
  # Limit coordinates to Canada only
  coord_sf(xlim = c(-141.5, -52), ylim = c(41.5, 84)) +
  theme_void() +
  # Styling
  coord_map(projection = 'lambert', parameters=c(49,77)) +
  labs(
    #title = "Canada Temperature on October 01, 2010",
    x = "Longitude", y = "Latitude"
  ) +
  theme(
    panel.background = element_rect(fill = "white"),
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

# Fit TF estimates
#remotes::install_github("dajmcdon/tflattices", subdir = "tflattices")
library(tflattices)

# Create a grid of unique longitude and latitude values
lon_grid <- sort(unique(temp1001$longitude))
lat_grid <- sort(unique(temp1001$latitude))

# Convert temperature data to a matrix
n_lon <- length(lon_grid)
n_lat <- length(lat_grid)
temp_grid <- matrix(NA, ncol = n_lon, nrow = n_lat)
for (i in 1:nrow(temp1001)) {
  lon_idx <- which(lon_grid == temp1001$longitude[i])
  lat_idx <- which(lat_grid == temp1001$latitude[i])
  temp_grid[lat_idx, lon_idx] <- temp1001$temperature[i]
}

# Fit the ETF model to the temperature grid
k <- 2L
etf_fit <- etfgrid(y = temp_grid, korder = rep(k, 2))
# choose the largest lambda
etf_est_tbl <- data.table(smoothed_temperature = etf_fit$theta[,1], temperature = etf_fit$y[,1])
etf_est_tbl

# Add the smoothed temperatures back to the data frame
temp_res <- temp1001 %>%
  left_join(etf_est_tbl, by = c("temperature" = "temperature"))

# Figure 7 in the manuscript
# visualize the smoothed temperature estimates
ggplot() +
  # Add temperature raster
  geom_tile(data = temp_res,
              aes(x = longitude, y = latitude, fill = smoothed_temperature),
              alpha = 0.8) +
  # Add Canada borders
  geom_polygon(data = canada_map,
               aes(x = long, y = lat, group = group),
               fill = NA, color = "black", size = 0.2, alpha = 0.7) +
  # Color scale
  scale_fill_viridis_c(name = "Temperature (°C)", option = "plasma") +
  # Limit coordinates to Canada only
  # coord_sf(xlim = c(-141.5, -52), ylim = c(41.5, 84)) +
  theme_void() +
  # Styling
  coord_map(projection = 'lambert', parameters=c(49,77)) +
  labs(
    #title = "Canada Temperature on October 01, 2010",
    x = "Longitude", y = "Latitude"
  ) +
  theme(
    panel.background = element_rect(fill = "white"),
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom",
    legend.key.width = unit(3, "picas")
  )

ggsave("fig/can-temp-grid.png", width = 8, height = 6, dpi = 300)
