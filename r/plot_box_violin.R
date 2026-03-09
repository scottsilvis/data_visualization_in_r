# R/plot_box_violin.R
source("R/00_setup.R")
source("R/01_load_data.R")

# ---------------------------
# Define variables
# ---------------------------
group_var <- "group"      # categorical variable (x-axis)
value_var <- "value"      # numeric variable (y-axis)

# ---------------------------
# Violin Plot
# ---------------------------

p_violin <- ggplot(df, aes(x = .data[[group_var]], y = .data[[value_var]])) +
  geom_violin(trim = FALSE, alpha = 0.8) +
  geom_boxplot(width = 0.15, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.35, size = 1) +
  labs(
    title = "Distribution by Group",
    x = "Group",
    y = "Outcome"
  )

print(p_violin)
save_fig(p_violin, "violin_box_jitter.png", width = 6.0, height = 4.5)