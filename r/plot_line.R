# R/plot_line.R
source("R/00_setup.R")
source("R/01_load_data.R")

# Example columns: time, value, group
time_var <- "time_numeric"
value_var <- "value"
group_var <- "group"

p_line <- ggplot(df, aes(x = .data[[time_var]], y = .data[[value_var]], group = .data[[group_var]])) +
  stat_summary(aes(color = .data[[group_var]]), fun = mean, geom = "line", linewidth = 1) +
  stat_summary(aes(color = .data[[group_var]]), fun.data = mean_se, geom = "errorbar", width = 0.1) +
  stat_summary(aes(color = .data[[group_var]]), fun = mean, geom = "point", size = 2) +
  labs(
    title = "Mean Trajectories (±SE)",
    x = "Time",
    y = "Outcome",
    color = "Group"
  )

print(p_line)
save_fig(p_line, "line_mean_se.png", width = 6.5, height = 4.5)