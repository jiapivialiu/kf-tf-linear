#remotes::install_github("jiapivialiu/rtestim")
library(rtestim)
library(ggplot2)
library(dplyr)
library(tidyr)

# load subnational data ----
#load("data/all_country_data.rda")
#library(dplyr)
#all_country_data %>%
#  filter(origin == "Canada") %>%
#  select(data_urls) # get url
library(readr)
url <- "https://health-infobase.canada.ca/src/data/covidLive/covid19.csv"
can_dat <- read_csv(url)
can_dat %>%
  group_by(reporting_week, reporting_year, prname) %>%
  summarise(n = n(),
            total_cases = sum(numdeaths))

can_dat_national <- can_dat %>%
  mutate(totalcases = as.numeric(totalcases)) %>%
  filter(prname == "Canada", !is.na(totalcases)) %>%
  select(date, totalcases) %>%
  mutate(date = as.Date(date,format = "%d-%m-%Y"))

bc_dat <- can_dat %>%
  filter(prname == "British Columbia") %>%
  select(date, totalcases) %>%
  mutate(totalcases = as.numeric(totalcases)) %>%
  filter(!is.na(totalcases)) %>%
  mutate(date = as.Date(date,format = "%d-%m-%Y"))

# remove the first coupld of months
bc_dat <- bc_dat %>%
  arrange(date) %>%
  slice(-(1:60))
fit <- estimate_rt(observed_counts = pmax(diff(bc_dat$totalcases), 0),
                   korder = 2L,
                   x = bc_dat$date[-1])
fig <- plot(fit) +
  scale_x_date(expand = expansion()) +
  scale_color_viridis_c(trans = "log10",
                        breaks = c(1, 10, 1e2L, 1e3L, 1e4L, 1e5L, 1e6L),
                        labels = c(1, 10, expression(10^2), expression(10^3),
                                   expression(10^4), expression(10^5),
                                   expression(10^6)),
                        name = expression(lambda)) +
  labs(y = "Instanteneous Reproduction Number", x = "Date") +
  theme(legend.position = "bottom", legend.key.width = unit(.1, "npc"))

#
# colnames(fit$Rt) <- round(fit$lambda, 3)
# df <- data.table(fit$Rt,
#                  date = bc_dat$date
# ) %>%
#   pivot_longer(cols = -date,
#                names_to = "lambda",
#                values_to = "value") %>%
#   mutate(lambda = as.numeric(lambda))
#
# # Figure 6 in the manuscript
# fig <- df %>%
#   group_by(lambda) %>%
#   ggplot(aes(x = date)) +
#   geom_line(aes(y = value, color = lambda, group = lambda)) +
#   scale_x_date(date_labels = "%Y-%m", date_breaks = "5 month") +
#   #scale_color_continuous(low = "lightblue", high = "darkblue", guide = "none") +
#   scale_color_continuous(low = "red", high = "blue", trans = "log10",
#                          breaks = c(1, 1e2L, 1e3L, 1e4L, 1e5L, 1e6L),
#                          labels = c(1, expression(10^2), expression(10^3),
#                                     expression(10^4), expression(10^5),
#                                     expression(10^6)),
#                          name = expression(lambda)) +
#   labs(y = "Instanteneous Reproduction Number", x = "Date") +
#   theme_bw() +
#   theme(legend.position = "bottom") +
#   geom_hline(yintercept = 1, linetype = "dashed")
print(fig)
ggsave("fig/bc-covid.pdf", width = 8, height = 4)

######## misc ########
#
## load data via the url:
##url <- "https://github.com/epiforecasts/EpiNow2/blob/main/data/example_confirmed.rda"
##destfile <- tempfile(fileext = ".rda")
##download.file(url, destfile, mode = "wd")
##load(destfile)
#load(here::here("data/example_confirmed.rda"))
#fit <- estimate_rt(observed_counts = example_confirmed$confirm,
#                   korder = 2L,
#                   x = example_confirmed$date,
#                   linear_solver = "qr")
#plot(fit) + scale_fill_viridis_c()
#
#colnames(fit$Rt) <- round(fit$lambda, 3)
#
#df <- data.table(fit$Rt,
#                 date = example_confirmed$date
#) %>%
#  pivot_longer(cols = -date,
#               names_to = "lambda",
#               values_to = "value") %>%
#  mutate(lambda = as.numeric(lambda))
#
#df %>%
#  group_by(lambda) %>%
#  ggplot(aes(x = date)) +
#  geom_line(aes(y = value, color = lambda, group = lambda)) +
#  scale_x_date(date_labels = "%Y-%m", date_breaks = "1 month") +
#  #scale_color_continuous(low = "lightblue", high = "darkblue", guide = "none") +
#  scale_color_continuous(low = "lightblue", high = "darkblue", trans = "log10",
#                         breaks = c(1, 1e2L, 1e3L, 1e4L, 1e5L, 1e6L),
#                         labels = c(1, expression(10^2), expression(10^3),
#                                    expression(10^4), expression(10^5),
#                                    expression(10^6))) +
#  theme_bw() +
#  theme(legend.position = "bottom") +
#  geom_hline(yintercept = 1)
#
#
## use the Canada Covid19 data from the package `rtestim` ----
#load("data/cancovid.rda")
#fit <- estimate_rt(observed_counts = cancovid$incident_cases[-(1:60)],
#                   korder = 2L,
#                   x = cancovid$date[-(1:60)],
#                   linear_solver = "qr")
#
#plot(fit) + scale_fill_viridis_c()
#
#colnames(fit$Rt) <- round(fit$lambda, 3)
#df <- data.table(fit$Rt,
#                 date = cancovid$date[-(1:60)]
#) %>%
#  pivot_longer(cols = -date,
#               names_to = "lambda",
#               values_to = "value") %>%
#  mutate(lambda = as.numeric(lambda))
#
#df %>%
#  group_by(lambda) %>%
#  ggplot(aes(x = date)) +
#  geom_line(aes(y = value, color = lambda, group = lambda)) +
#  labs(x = "Time", y = "Rt Value") +
#  #scale_color_continuous(low = "lightblue", high = "darkblue", guide = "none") +
#  scale_color_continuous(low = "lightblue", high = "darkblue", trans = "log10", breaks = c(1, 1e2L, 1e3L, 1e4L, 1e5L, 1e6L), labels = c(1, expression(10^2), expression(10^3), expression(10^4), expression(10^5), expression(10^6)))
#theme_bw() +
#  theme(legend.position = "bottom") +
#  geom_hline(yintercept = 1)
