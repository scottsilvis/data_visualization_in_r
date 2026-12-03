# 00_setup.R
# Purpose: Load packages and supply defaults for standalone plotting scripts.
# Source from the project root before using the figure export helper.
# The study runner declares its own dependencies in run_study.R.

# ---- Load plotting and data packages ----

suppressPackageStartupMessages({
  library(tidyverse)
  library(dplyr)
  library(readr)
  library(janitor)
  library(here)
  library(scales)
  library(paletteer)
})

# --------------------------------------------------
# Global plotting defaults
# --------------------------------------------------
num_conditions = 3
my_colors_discrete <- "lisa::FridaKahlo"
my_colors_continuous <- "pals::coolwarm"

# --------------------------------------------------
# Default export helper
# --------------------------------------------------
# plot: ggplot object. filename and folder: single path strings.
# width and height: numeric inches. dpi: numeric resolution for raster files.
# device: optional ggsave device. Returns the saved path invisibly.
save_fig <- function(plot, filename, width = 6.5, height = 4.5, dpi = 600,
                     folder = here("figs", "final"), device = NULL) {
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  out_path <- file.path(folder, filename)
  ggsave(
    filename = out_path,
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    device = device
  )
  message("Saved: ", out_path)
  invisible(out_path)
}