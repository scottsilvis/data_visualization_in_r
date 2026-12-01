# Run from the study root with Rscript 00_run.R.
# Keep reusable code in r/. Put study-specific settings and notes here.
study <- list(
  title = "Synthetic treatment study",
  template_start = NULL, # Set to the template commit when starting a study fork.
  timezone = "America/Chicago",
  datasets = list(
    endpoint = "data/examples/endpoint.csv",
    visits = "data/examples/visits.csv"
  ),
  analyses = list(
    endpoint = list(
      data = "endpoint", # Options: "endpoint", "visits" (match the data layout).
      method = "one_way_anova", # Options: "one_way_anova", "repeated_measures".
      id = "subject_id", outcome = "value", group = "treatment",
      group_levels = c("Control", "Low", "High"),
      confidence = 0.95,
      annotate = "High - Control", # Options: any reported contrast, or NULL.
      notes = ""
    ),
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

if (sys.nframe() == 0L) {
  source("r/study_analysis.R")
  source("r/study_report.R")
  source("r/run_study.R")
  args <- commandArgs(trailingOnly = TRUE) # Optional analysis names, e.g. visits.
  run_study(study, analyses = if (length(args)) args else names(study$analyses))
}
