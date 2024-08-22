runtimes <- readRDS(here::here("src/exp-runtime/kf_runtime-pilot.RDS"))

library(ggplot2)
runtimes %>%
  select(len, nlambda, k, method, runtime) %>% 
  group_by(len, method, k, nlambda) %>% 
  summarise(runtime = mean(runtime)) %>%
  filter(nlambda == 10) %>%
  ggplot(aes(y = runtime, x = method)) + 
  stat_boxplot(aes(col = method)) +
  scale_color_brewer(palette = "Set1") + 
  scale_y_log10() + 
  theme_bw()

head(runtimes)
runtimes %>%
  select(len, nlambda, k, method, runtime) %>% 
  group_by(len, method, k, nlambda) %>% 
  summarise(runtime = mean(runtime)) %>%
  #filter(nlambda == 30) %>% 
  ggplot(aes(y = runtime, x = len)) + 
  geom_point(aes(col = method, alpha=nlambda)) +
  scale_color_brewer(palette = "Set1") + 
  scale_y_log10() + 
  scale_x_log10() + 
  theme_bw()

runtimes <- readRDS(here::here("src/exp-runtime/kf_runtime-pilot3.RDS"))
runtimes %>%
  select(len, k, method, runtime) %>% 
  group_by(len, method, k) %>% 
  summarise(runtime = mean(runtime)) %>%
  ggplot(aes(y = runtime, x = len)) + 
  geom_point(aes(col = method)) +
  scale_color_brewer(palette = "Set1") + 
  scale_y_log10() + 
  scale_x_log10() + 
  theme_bw()

