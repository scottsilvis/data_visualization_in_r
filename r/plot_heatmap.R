# R/plot_heatmap.R
source("R/00_setup.R")
source("R/01_load_data.R")

# Requires columns like: x_cat, y_cat, value
x_var <- "timepoint"
y_var <- "group"
fill_var <- "value"

# Optional: aggregate if you have multiple rows per tile
heat_df <- df |>
  group_by(.data[[x_var]], .data[[y_var]]) |>
  summarise(tile_value = mean(.data[[fill_var]], na.rm = TRUE), .groups = "drop")

p_heat <- ggplot(heat_df, aes(x = .data[[x_var]], y = .data[[y_var]], fill = tile_value)) +
  geom_tile() +
  scale_fill_continuous(labels = label_number()) +
  labs(
    title = "Heatmap (Mean Value)",
    x = "X",
    y = "Y",
    fill = "Mean"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_heat)
save_fig(p_heat, "heatmap_mean.png", width = 6.5, height = 4.8)