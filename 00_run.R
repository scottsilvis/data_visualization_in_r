# 00_run.R
# Purpose: Configure and run one study from the repository root.
# Run all analyses: Rscript 00_run.R
# Run selected analyses: Rscript 00_run.R endpoint visits
# Outputs: A timestamped folder with the study report, tables, figures, and run record.
# The example settings below run against the included synthetic CSVs.
study <- list(
  # ---- Study identity and timestamps ----
  # Give the report a title (one string). Record the source template's Git commit
  # when starting a fork. NULL leaves it unspecified. The time zone controls
  # folder names and defaults to America/Chicago. Use an IANA zone such as "UTC".
  title = "Synthetic treatment study",
  template_start = NULL, # Set to the template commit when starting a study fork.
  timezone = "America/Chicago",

  # ---- Datasets ----
  # Each name identifies a dataset. Its value is one CSV path relative to the
  # study root. Replace the example paths with study inputs and update the
  # inline data options below. See data/README.md for column and row examples.
  datasets = list(
    endpoint = "data/examples/endpoint.csv",
    visits = "data/examples/visits.csv"
  ),

  # ---- Analyses ----
  # Each name becomes an output subfolder and a command-line selection.
  # Choose a method explicitly. id, outcome, group, and time are exact CSV
  # headers (one string each). Copy a block to add a named analysis.
  analyses = list(
    # ---- Independent groups ----
    # Use one row per subject. Supply group_levels in display and contrast
    # order (a character vector). The example uses 95% confidence intervals.
    # annotate selects one label for the figure. NULL suppresses the label.
    # The report includes every Tukey comparison. notes is optional prose.
    endpoint = list(
      data = "endpoint", # Options: "endpoint", "visits" (match the data layout).
      method = "one_way_anova", # Options: "one_way_anova", "repeated_measures".
      id = "subject_id", outcome = "value", group = "treatment",
      group_levels = c("Control", "Low", "High"),
      confidence = 0.95,
      annotate = "High - Control", # Options: any reported contrast, or NULL.
      notes = ""
    ),

    # ---- Repeated measures ----
    # Use one row per subject and visit. Supply group_levels and time_levels
    # in the intended order (character vectors). contrast is c(first, second)
    # and estimates first minus second at contrast_visit. The example compares
    # High with Control at Week 8 using a 95% confidence interval.
    # Use notes for study-specific methods or the rationale for a choice.
    visits = list(
      data = "visits", # Options: "endpoint", "visits" (match the data layout).
      method = "repeated_measures", # Options: "one_way_anova", "repeated_measures".
      id = "subject_id", outcome = "value", group = "treatment", time = "visit",
      group_levels = c("Control", "Low", "High"),
      time_levels = c("Baseline", "Week 4", "Week 8"),
      contrast = c("High", "Control"), # Options: two group levels; first minus second.
      contrast_visit = "Week 8", # Options: "Baseline", "Week 4", "Week 8".
      confidence = 0.95,
      notes = ""
    )
  )
)

# ---- Run the study ----
# Command-line arguments are analysis names (character vector). With no names,
# run every configured analysis. Sourcing this file only loads the settings.
if (sys.nframe() == 0L) {
  source("r/study_analysis.R")
  source("r/study_report.R")
  source("r/run_study.R")
  args <- commandArgs(trailingOnly = TRUE) # Optional analysis names, e.g. visits.
  selected_analyses <- names(study$analyses)
  if (length(args) > 0L) {
    selected_analyses <- args
  }
  run_study(study, analyses = selected_analyses)
}
