# Relative error to the truth
rerr_plot1 <- results %>%
  group_by(len, linear_solver) %>%
  summarise(RErr = median(RErr, na.rm = TRUE)) %>%
  ggplot(aes(x = len, y = RErr)) +
  geom_line(aes(color = linear_solver)) +
  scale_color_brewer(palette = "Set1") +
  scale_y_log10() +
  scale_x_log10() + 
  labs(title = "Relative Error by Linear Solver", x = "Design Size", 
       y = "Relative Error to the Truth") +
  theme_bw()
print(rerr_plot1)

rerr_plot2 <- results %>%
  ggplot(aes(x = as.factor(len), y = RErr)) +
  geom_boxplot(aes(fill = linear_solver)) +
  scale_fill_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Relative Error by Linear Solver", x = "Design Size", 
       y = "Relative Error to the Truth") +
  theme_bw()
print(rerr_plot2)

# relative residual
rres_plot1 <- results %>%
  group_by(len, linear_solver) %>%
  summarise(RRes = median(RRes, na.rm = TRUE)) %>%
  ggplot(aes(x = len, y = RRes)) +
  geom_line(aes(color = linear_solver)) +
  scale_color_brewer(palette = "Set1") +
  scale_y_log10() +
  scale_x_log10() + 
  labs(title = "Relative Residual by Linear Solver", x = "Design Size", 
       y = "Relative Residual") +
  theme_bw()
print(rres_plot1)

rres_plot2 <- results %>%
  ggplot(aes(x = as.factor(len), y = RRes)) +
  geom_boxplot(aes(fill = linear_solver)) +
  scale_fill_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Relative Residual by Linear Solver", x = "Design Size", 
       y = "Relative Residual") +
  theme_bw()
print(rres_plot2)

# squared root of mean squared error
smse_plot1 <- results %>%
  group_by(len, linear_solver) %>%
  summarise(smse = median(SMSE, na.rm = TRUE)) %>%
  ggplot(aes(x = len, y = smse)) +
  geom_line(aes(color = linear_solver)) +
  scale_color_brewer(palette = "Set1") +
  scale_y_log10() +
  scale_x_log10() + 
  labs(title = "Squared root of MSE by Linear Solver", x = "Design Size", 
       y = "Squared root of MSE") +
  theme_bw()
print(smse_plot1)

smse_plot2 <- results %>%
  ggplot(aes(x = as.factor(len), y = SMSE)) +
  geom_boxplot(aes(fill = linear_solver)) +
  scale_fill_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Squared root of MSE by Linear Solver", x = "Design Size", 
       y = "Squared root of MSE") +
  theme_bw()
print(smse_plot2)

# runtimes
runtime_plot1 <- results %>%
  group_by(len, linear_solver) %>%
  summarise(runtime = median(runtime, na.rm = TRUE)) %>%
  ggplot(aes(x = len, y = runtime)) +
  geom_line(aes(color = linear_solver)) +
  scale_color_brewer(palette = "Set1") +
  scale_y_log10() +
  scale_x_log10() + 
  labs(title = "Runtime by Linear Solver", x = "Design Size", 
       y = "Runtime in seconds") +
  theme_bw()
print(runtime_plot1)

runtime_plot2 <- results %>%
  ggplot(aes(x = as.factor(len), y = runtime.1/1e6, fill = linear_solver)) +
  geom_boxplot() +
  scale_fill_brewer(palette = "Set1") +
  scale_y_log10() +
  labs(title = "Runtime by Linear Solver", x = "Design Size", 
       y = "Runetime in seconds") +
  theme_bw()
print(runtime_plot2)

results %>%
  group_by()


