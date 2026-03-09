# R/plot_boxplot.R
source("R/00_setup.R")
source("R/01_load_data.R")

# ---------------------------
# Define variables
# ---------------------------
group_var <- "group"      # categorical variable (x-axis)
value_var <- "value"      # numeric variable (y-axis)

# ---------------------------
# Box and whisker plot
# ---------------------------
p_box <- ggplot(df, aes(x = .data[[group_var]], y = .data[[value_var]])) +
  geom_boxplot(
    width = 0.6,
    outlier.shape = NA,
    linewidth = 0.5
  ) +
  geom_jitter(
    width = 0.15,
    alpha = 0.4,
    size = 1.5
  ) +
  labs(
    title = "Outcome by Group",
    x = "Group",
    y = "Measurement"
  )

print(p_box)

save_fig(p_box, "boxplot_group_comparison.png", width = 5.5, height = 4.5)