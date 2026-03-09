# R/facet_boxplot.R
source("R/00_setup.R")

# ---------------------------
# Load data (match your project convention)
# ---------------------------
raw_path <- here("data", "raw", "experiment.csv")
stopifnot(file.exists(raw_path))

df <- readr::read_csv(raw_path, show_col_types = FALSE) |>
  janitor::clean_names() |>
  mutate(
    calf_id   = as.factor(calf_id),
    week      = as.integer(week),
    stimulant = as.factor(stimulant),
    # Normalize labels so it matches your "treatment vs control" framing
    response = dplyr::recode(response,
      "Responder" = "Treatment",
      .default = response
    ),
    response = factor(response, levels = c("Control", "Treatment", "Non Responder"))
  )

# ---------------------------
# Reshape: 3 frequency columns -> CellType + Frequency
# ---------------------------
df_long <- df |>
  pivot_longer(
    cols = starts_with("frequency_of_if_ng_"),
    names_to = "cell_type",
    values_to = "frequency"
  ) |>
  mutate(
    cell_type = recode(cell_type,
      "frequency_of_if_ng_cd4_cells"   = "IFNG+ CD4+",
      "frequency_of_if_ng_cd8a_cells"  = "IFNG+ CD8+",
      "frequency_of_if_ng_cd335_cells" = "IFNG+ CD335+"
    ),
    cell_type = factor(cell_type, levels = c("IFNG+ CD4+", "IFNG+ CD8+", "IFNG+ CD335+")),
    frequency = as.numeric(frequency)
  )

# ---------------------------
# Plot helper
# ---------------------------
make_week_plot <- function(wk) {
  p <- df_long |>
    filter(week == wk) |>
    ggplot(aes(x = cell_type, y = frequency, fill = response)) +
    geom_boxplot(width = 0.65, outlier.shape = NA, linewidth = 0.5) +
    geom_point(
      aes(color = response), 
      position = position_jitterdodge(
        jitter.width = 0.12,
        dodge.width = 0.65
      ),
      alpha = 0.5, 
      size = 1.6, 
      show.legend = FALSE) +
    facet_wrap(~ stimulant) +
    scale_fill_paletteer_d(my_colors_discrete) +
    scale_color_paletteer_d(my_colors_discrete) +
    labs(
      title = paste0("IFN\u03B3+ Cell Frequencies (Week ", wk, ")"),
      x = "Cell Type",
      y = "Frequency",
      fill = "Group"
    ) +
    theme_bw() +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 20, hjust = 1)
    )

  p
}

# ---------------------------
# Make + save Week 40 and Week 48 plots
# ---------------------------
p40 <- make_week_plot(40)
p48 <- make_week_plot(48)

print(p40)
print(p48)

save_fig(p40, "facet_boxplot_week40.png", width = 8.5, height = 4.5)
save_fig(p48, "facet_boxplot_week48.png", width = 8.5, height = 4.5)