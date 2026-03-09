# R/plot_bar.R
source("R/00_setup.R")
source("R/01_load_data.R")

# ---------------------------
# Define variables
# ---------------------------
group_var <- "group"      # categorical variable (x-axis)
value_var <- "value"      # numeric variable (y-axis)

# ---------------------------
# Bar Graph
# ---------------------------

summary_df <- df |>
  group_by(.data[[group_var]]) |>
  summarise(
    mean = mean(.data[[value_var]], na.rm = TRUE),
    se = sd(.data[[value_var]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[value_var]]))),
    .groups = "drop"
  )

p_bar <- ggplot(summary_df, aes(x = .data[[group_var]], y = mean, fill = .data[[group_var]])) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_fill_paletteer_d(my_colors_discrete) +
  labs(
    title = "Group Means (±SE)",
    x = "Group",
    y = "Mean outcome"
  )

print(p_bar)
save_fig(p_bar, "bar_mean_se.png", width = 5.5, height = 4.5)