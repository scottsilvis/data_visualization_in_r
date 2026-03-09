# R/plot_hist_density.R
source("R/00_setup.R")
source("R/01_load_data.R")

# ---------------------------
# Define variables
# ---------------------------
group_var <- "group"      # categorical variable (x-axis)
value_var <- "value"      # numeric variable (y-axis)

# ---------------------------
# Histogram Density
# ---------------------------

p_hist <- ggplot(df, aes(x = .data[[value_var]])) +
  geom_histogram(bins = 30, alpha = 0.8) +
  labs(
    title = "Histogram",
    x = "Value",
    y = "Count"
  )

p_density <- ggplot(df, aes(x = .data[[value_var]], fill = .data[[group_var]])) +
  geom_density(alpha = 0.35) +
  labs(
    title = "Density by Group",
    x = "Value",
    y = "Density",
    fill = "Group"
  )

print(p_hist)
print(p_density)

save_fig(p_hist, "histogram.png", width = 6.0, height = 4.5)
save_fig(p_density, "density_by_group.png", width = 6.0, height = 4.5)