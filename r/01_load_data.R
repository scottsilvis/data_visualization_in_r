# R/01_load_data.R
# Generic loader helper for CSV files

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