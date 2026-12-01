# 00_run.R
# Purpose: Configure and run one study from the repository root.
# Run all analyses: Rscript 00_run.R
# Run selected analyses: Rscript 00_run.R endpoint visits
# Outputs: A timestamped folder with the study report, tables, figures, and run record.
# The example settings below run against the included synthetic CSVs.
study <- list(
  # ---- Study identity and timestamps ----
  # Set the report title and the IANA time zone for output timestamps.
  title = "Synthetic treatment study",
  timezone = "America/Chicago",

  # ---- Datasets ----
  # Set each dataset name to a CSV path relative to the study root.
  # Update the inline dataset options below if you rename one.
  # See data/README.md for input templates.
  datasets = list(
    endpoint = "data/examples/endpoint.csv",
    visits = "data/examples/visits.csv",
    classification = "data/examples/classification.csv"
  ),

  # ---- Analyses ----
  # Set data and method for each named analysis. Use exact CSV headers
  # for id, outcome, group, and time.
  analyses = list(
    # ---- Independent groups ----
    # Set group_levels in display and contrast order. confidence is a
    # proportion. Set annotate to a contrast label or NULL for no label.
    # Use notes for optional methods text.
    endpoint = list(
      data = "endpoint", # Options: "endpoint", "visits", "classification".
      method = "one_way_anova", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "value", group = "treatment",
      group_levels = c("Control", "Low", "High"),
      confidence = 0.95,
      annotate = "High - Control", # Options: any reported contrast, or NULL.
      notes = ""
    ),

    # ---- Independent groups, rank-based ----
    # Same layout as the ANOVA example. Dunn comparisons cover all pairs.
    # p_adjust: any stats::p.adjust method; default "holm".
    # annotate: any reported contrast, or NULL for no label. No confidence setting.
    endpoint_kruskal = list(
      data = "endpoint", # Options: "endpoint", "visits", "classification".
      method = "kruskal_dunn", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "value", group = "treatment",
      group_levels = c("Control", "Low", "High"),
      p_adjust = "holm",
      annotate = "High - Control",
      notes = ""
    ),

    # ---- Two independent groups, rank-sum ----
    # groups: two labels from the CSV; the first minus the second sets the
    # direction. Other groups in the file are excluded and reported.
    # alternative: "two.sided" (default), "greater" (first > second), or "less".
    # annotate: TRUE (default) adds the test caption to the figure; FALSE omits it.
    # Uses the tie-corrected normal approximation with continuity correction.
    endpoint_wilcoxon = list(
      data = "endpoint", # Options: "endpoint", "visits", "classification".
      method = "wilcoxon_rank_sum", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "value", group = "treatment",
      groups = c("High", "Control"),
      alternative = "two.sided",
      annotate = TRUE,
      notes = ""
    ),

    # ---- Paired visits, one group ----
    # Uses the visits CSV. group_level: one group label. visits: two visit
    # labels; the difference is the first minus the second. Subjects without
    # both outcomes are excluded and counted.
    # alternative: "two.sided" (default), "greater" (first > second), or "less".
    # confidence (paired t-test only): proportion, default 0.95.
    # annotate: TRUE (default) adds the test caption to the figure; FALSE omits it.
    visits_paired_t = list(
      data = "visits", # Options: "endpoint", "visits", "classification".
      method = "paired_t_test", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "value", group = "treatment", time = "visit",
      group_level = "High", # Options: "Control", "Low", "High".
      visits = c("Week 8", "Baseline"), # Options: two of "Baseline", "Week 4", "Week 8".
      alternative = "two.sided",
      confidence = 0.95,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Paired visits, signed-rank ----
    # Same settings without confidence. Uses the tie-corrected normal
    # approximation with continuity correction; zero differences are dropped.
    visits_signed_rank = list(
      data = "visits", # Options: "endpoint", "visits", "classification".
      method = "wilcoxon_signed_rank", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "value", group = "treatment", time = "visit",
      group_level = "Control", # Options: "Control", "Low", "High".
      visits = c("Week 8", "Baseline"), # Options: two of "Baseline", "Week 4", "Week 8".
      alternative = "two.sided",
      annotate = TRUE,
      notes = ""
    ),

    # ---- Repeated measures ----
    # Set group_levels and time_levels in display order. contrast compares
    # the first group minus the second at contrast_visit. confidence is a
    # proportion. Use notes for optional methods text.
    visits = list(
      data = "visits", # Options: "endpoint", "visits", "classification".
      method = "repeated_measures", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "value", group = "treatment", time = "visit",
      group_levels = c("Control", "Low", "High"),
      time_levels = c("Baseline", "Week 4", "Week 8"),
      contrast = c("High", "Control"), # Options: two group levels; first minus second.
      contrast_visit = "Week 8", # Options: "Baseline", "Week 4", "Week 8".
      confidence = 0.95,
      notes = ""
    ),

    # ---- Ridge logistic regression ----
    # Choose the positive class and numeric predictor columns. Tune lambda on
    # the training folds. Use NULL for automatic selection, or choose a grid
    # value and explain the override in override_reason.
    ridge = list(
      data = "classification", # Options: "endpoint", "visits", "classification".
      method = "ridge_logistic", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "repeated_measures", "ridge_logistic".
      id = "subject_id", outcome = "response", positive = "Yes",
      predictors = c("measurement_a", "measurement_b", "measurement_c"),
      seed = 6000L, folds = 5L, holdout = 0.2,
      lambda_grid = c(0.001, 0.01, 0.1, 1, 10, 15),
      metric = "roc_auc", # Options: "roc_auc", "log_loss".
      selection = "best_mean", # Options: "best_mean", "most_fold_wins".
      lambda_override = NULL,
      override_reason = "",
      notes = ""
    )
  )
)

# ---- Run the study ----
# Command-line arguments are analysis names (character vector). With no names,
# run every configured analysis. Sourcing this file only loads the settings.
if (sys.nframe() == 0L) {
  source("r/study_analysis.R")
  source("r/ridge_analysis.R")
  source("r/paired_analysis.R")
  source("r/study_report.R")
  source("r/run_study.R")
  args <- commandArgs(trailingOnly = TRUE) # Optional analysis names, e.g. visits.
  selected_analyses <- names(study$analyses)
  if (length(args) > 0L) {
    selected_analyses <- args
  }
  run_study(study, analyses = selected_analyses)
}
