# generate_test_data.R
# Purpose: Generate repeatable synthetic data for standalone plot scripts.
# Run from the project root with Rscript test/generate_test_data.R.
# Writes data/raw/experiment.csv with one row per subject and time point.
# The study runner uses its own checked-in examples under data/examples/.

library(dplyr)
library(readr)
library(here)

set.seed(42)

# ---------------------------
# Parameters
# ---------------------------

# n_subjects is a positive count. groups and timepoints are character vectors.
# If changing their labels, update the case_when mappings below.
n_subjects <- 60
groups <- c("Control", "Treatment_A", "Treatment_B")
timepoints <- c("Day0", "Day7", "Day14")

# ---------------------------
# Create subject assignments
# ---------------------------

subjects <- data.frame(
  subject_id = paste0("S", sprintf("%03d", 1:n_subjects)),
  group = sample(groups, n_subjects, replace = TRUE)
)

# ---------------------------
# Expand across timepoints
# ---------------------------

df <- expand.grid(
  subject_id = subjects$subject_id,
  timepoint = timepoints
) |>
  left_join(subjects, by = "subject_id")

# ---------------------------
# Simulate measurements
# ---------------------------

df <- df |>
  mutate(

    time_numeric = case_when(
      timepoint == "Day0" ~ 0,
      timepoint == "Day7" ~ 7,
      timepoint == "Day14" ~ 14
    ),

    # group baseline effects
    group_effect = case_when(
      group == "Control" ~ 0,
      group == "Treatment_A" ~ 2,
      group == "Treatment_B" ~ 4
    ),

    # simulate measurement
    value = 50 +
      group_effect +
      0.3 * time_numeric +
      rnorm(n(), 0, 3)
  ) |>
  select(subject_id, group, timepoint, time_numeric, value)

# ---------------------------
# Save dataset
# ---------------------------

out_path <- here("data", "raw", "experiment.csv")

dir.create(here("data", "raw"), recursive = TRUE, showWarnings = FALSE)

write_csv(df, out_path)

print(head(df))
message("Test dataset saved to: ", out_path)