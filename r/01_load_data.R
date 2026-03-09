# R/01_load_data.R
# Load raw data, clean column names, and create analysis-ready objects.

# Example: CSV input
raw_path <- here("data", "raw", "experiment.csv")
stopifnot(file.exists(raw_path))

df_raw <- read_csv(raw_path, show_col_types = FALSE) |>
  janitor::clean_names()

# ---- Minimal, opinionated cleaning pattern ----
# Adjust these to match your dataset.
df <- df_raw |>
  mutate(
    # Example coercions:
    group = as.factor(group),
    subject_id = as.factor(subject_id),
    timepoint = as.factor(timepoint),
    value = as.numeric(value)
  )

# ---- Optional: create commonly-used subsets ----
# e.g., baseline-only, treatment-only, etc.
df_baseline <- df |> filter(timepoint == "baseline")
df_treatment <- df |> filter(group != "control")

# ---- Sanity checks ----
message("Rows: ", nrow(df), " | Cols: ", ncol(df))
print(df |> select(where(is.numeric)) |> summary())

# Objects exported into your session:
# - df_raw (clean names only)
# - df (analysis-ready)
# - df_baseline, df_treatment (optional)