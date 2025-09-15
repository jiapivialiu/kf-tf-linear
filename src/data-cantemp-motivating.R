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
  #scale_color_continuous(low = "lightblue", high = "darkblue", guide = "none") +
  scale_color_continuous(low = "red", high = "blue", trans = "log10", 
                         breaks = c(1, 1e2L, 1e3L, 1e4L, 1e5L, 1e6L), 
                         labels = c(1, expression(10^2), expression(10^3), 
                                    expression(10^4), expression(10^5),
                                    expression(10^6)),
                         name = expression(lambda)) +
  labs(y = "Mean Daily Temperature (°C) at Station (KAMLOOPS A)", 
       x="Date") +
  theme_bw() + 
  theme(legend.position = "bottom")
ggsave(here::here("fig", "temp-motivating.pdf"), width = 10, height = 6)
