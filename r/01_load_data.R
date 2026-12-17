# 01_load_data.R
# Purpose: Read and clean CSV headers for standalone R scripts.
# Output: A tibble with standardized column names.

# path: one CSV path string. verbose: logical flag for file and size messages.

load_clean_csv <- function(path, verbose = TRUE) {
  stopifnot(file.exists(path))

  df <- readr::read_csv(path, show_col_types = FALSE) |>
    janitor::clean_names()

  if (verbose) {
    message("Loaded: ", path)
    message("Rows: ", nrow(df), " | Cols: ", ncol(df))
  }
  df
}