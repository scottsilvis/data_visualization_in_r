# R/plot_scatter.R
source("R/00_setup.R")
source("R/01_load_data.R")

# REQUIRED COLUMNS (example): x, y, group
# Replace x_var/y_var/group_var with your column names
x_var <- "time_numeric"
y_var <- "value"
group_var <- "group"

p_scatter <- ggplot(df, aes(x = .data[[x_var]], y = .data[[y_var]])) +
  geom_point(aes(shape = .data[[group_var]]), size = 2, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Scatter with Linear Fit",
    x = "X axis label",
    y = "Y axis label",
    shape = "Group"
  )

print(p_scatter)
save_fig(p_scatter, "scatter_lm.png", width = 6.5, height = 4.5)