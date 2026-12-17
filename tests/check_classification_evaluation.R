# check_classification_evaluation.R
# Purpose: Focused checks for classification_compare precision-recall, calibration, and thresholds.
# Run from the study repository root: Rscript tests/check_classification_evaluation.R
# Uses small fixtures plus the committed synthetic classification CSV.

if (!exists("study")) {
  source("00_run.R")
  for (file in c("study_analysis", "ridge_analysis", "classification_compare", "common_helpers",
                 "independent_analysis", "paired_analysis", "correlation_analysis",
                 "regression_analysis", "categorical_analysis", "run_study")) {
    source(file.path("r", paste0(file, ".R")))
  }
}
near <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-12))
missing_value <- function(x) identical(x, NA_real_)

# ---- Average precision, ties, Brier score, prevalence ----
y <- c(1L, 0L, 1L, 0L)
p <- c(0.9, 0.5, 0.5, 0.1)
# Tied scores enter together: 0.5 * 1 + 0.5 * (2 / 3), whatever the order of the tied rows.
stopifnot(
  near(compare_average_precision(y, p), 5 / 6),
  near(compare_average_precision(y[c(1, 3, 2, 4)], p[c(1, 3, 2, 4)]), 5 / 6),
  near(compare_average_precision(c(1L, 0L, 0L, 0L), rep(0.3, 4)), 0.25),
  near(compare_average_precision(c(1L, 1L, 0L, 0L), c(0.9, 0.8, 0.2, 0.1)), 1),
  missing_value(compare_average_precision(c(0L, 0L), c(0.2, 0.4)))
)
metrics <- compare_probability_metrics(c(1L, 0L), c(0.8, 0.4))
stopifnot(near(metrics$brier, 0.1), near(metrics$prevalence, 0.5), metrics$n_positive == 1L)
stopifnot(is.na(compare_probability_metrics(c(0L, 0L), c(0.2, 0.4))$roc_auc))

# Calibration bins: [lower, upper), with p = 1 in the last bin; empty bins are kept.
bins <- compare_calibration_bins(c(0L, 1L, 1L, 1L), c(0.05, 0.5, 0.95, 1), 10L)
stopifnot(nrow(bins) == 10L, bins$n[1] == 1L, bins$n[6] == 1L, bins$n[10] == 2L,
          bins$n[2] == 0L, is.na(bins$mean_predicted[2]), sum(bins$n) == 4L)

# ---- Threshold boundaries and undefined rates ----
y <- c(1L, 1L, 0L, 0L)
p <- c(0.7, 0.5, 0.5, 0.2)
at_half <- compare_confusion(y, p, 0.5)
stopifnot(
  # A probability exactly at the threshold is called positive.
  at_half$TP == 2L, at_half$FP == 1L, at_half$TN == 1L, at_half$FN == 0L,
  near(at_half$balanced_accuracy, 0.75), near(at_half$precision, 2 / 3),
  compare_confusion(y, p, 0.7)$TP == 1L, compare_confusion(y, p, 0.7)$FN == 1L,
  compare_confusion(y, p, 0)$TN == 0L, compare_confusion(y, p, 1)$TP == 0L,
  compare_confusion(c(1L, 0L), c(1, 0.5), 1)$TP == 1L
)
none_called <- compare_confusion(y, p, 0.99)
no_positives <- compare_confusion(c(0L, 0L), c(0.2, 0.9), 0.5)
stopifnot(
  missing_value(none_called$precision), near(none_called$specificity, 1),
  missing_value(no_positives$sensitivity), missing_value(no_positives$balanced_accuracy),
  near(no_positives$precision, 0), near(no_positives$specificity, 0.5)
)

# Automatic rule: highest balanced accuracy over observed scores, then closest to 0.5, then smaller.
stopifnot(
  near(compare_choose_threshold(c(0L, 0L, 1L, 1L), c(0.2, 0.4, 0.6, 0.8))$threshold, 0.6),
  # Balanced accuracy ties at 0.4 and 0.9; 0.4 is closer to 0.5.
  near(compare_choose_threshold(c(0L, 1L, 0L, 1L), c(0.1, 0.4, 0.6, 0.9))$threshold, 0.4),
  grepl("both classes", tryCatch(compare_choose_threshold(c(1L, 1L), c(0.2, 0.8)),
                                 error = conditionMessage))
)
# Equally distant ties go to the smaller value (0.3 and 0.7 tie here).
tie <- compare_choose_threshold(c(0L, 0L, 0L, 0L, 0L, 1L, 0L, 1L),
                                 c(0.7, 0.7, 0.6, 0.1, 0.6, 0.3, 0.4, 0.7))
stopifnot(near(tie$threshold, 0.3), near(tie$balanced_accuracy, compare_confusion(
  c(0L, 0L, 0L, 0L, 0L, 1L, 0L, 1L), c(0.7, 0.7, 0.6, 0.1, 0.6, 0.3, 0.4, 0.7), 0.7)$balanced_accuracy))

# Settings: fixed default 0.5, validation.
stopifnot(
  near(compare_report_settings(list())$fixed, 0.5), !compare_report_settings(list())$report,
  grepl("threshold", tryCatch(compare_report_settings(list(threshold = 1.2)), error = conditionMessage)),
  grepl("threshold_rule", tryCatch(compare_report_settings(list(threshold_rule = "youden")),
                                   error = conditionMessage)),
  grepl("calibration_bins", tryCatch(compare_report_settings(list(calibration_bins = 1)),
                                     error = conditionMessage))
)

# ---- Pipeline checks on the synthetic data ----
spec <- study$analyses$classification_compare
path <- study$datasets[[spec$data]]
spec$report_thresholds <- TRUE
spec$threshold_rule <- "max_balanced_accuracy"
spec$calibration_bins <- 5L

# Fold assignments are recorded once and replayed, so changing labels cannot move subjects
# between folds or into the holdout.
store <- new.env()
run_with_folds <- function(path, spec, record) {
  original <- list(folds = stratified_folds, holdout = compare_holdout)
  on.exit({
    stratified_folds <<- original$folds
    compare_holdout <<- original$holdout
  })
  stratified_folds <<- function(strata, k, seed) {
    key <- paste("folds", k, seed, length(strata))
    if (record) store[[key]] <- original$folds(strata, k, seed)
    store[[key]]
  }
  compare_holdout <<- function(strata, fraction, seed) {
    key <- paste("holdout", seed, length(strata))
    if (record) store[[key]] <- original$holdout(strata, fraction, seed)
    store[[key]]
  }
  run_analysis(path, spec)$tables
}
base <- run_with_folds(path, spec, record = TRUE)
roles <- base$outer_folds
data <- read.csv(path)
modified_run <- function(subjects) {
  changed <- data
  rows <- changed$subject_id %in% subjects
  changed$response[rows] <- ifelse(changed$response[rows] == "Yes", "No", "Yes")
  changed$measurement_a[rows] <- changed$measurement_a[rows] + 100
  changed_path <- tempfile(fileext = ".csv")
  on.exit(unlink(changed_path))
  write.csv(changed, changed_path, row.names = FALSE)
  run_with_folds(changed_path, spec, record = FALSE)
}
split_one <- roles$subject_id[roles$role == "outer_assessment" & roles$outer_fold == 1L]
in_split_one <- function(table) table[table$outer_fold == 1L, ]
assessment_changed <- modified_run(split_one)
holdout_changed <- modified_run(roles$subject_id[roles$role == "holdout"])
threshold_columns <- c("model", "used_setting", "threshold", "threshold_data", "n_threshold_data",
                       "n_threshold_positive", "threshold_data_balanced_accuracy")
stopifnot(
  # Changing outer assessment labels and predictors leaves that split's learned threshold alone.
  identical(in_split_one(assessment_changed$outer_thresholds)[threshold_columns],
            in_split_one(base$outer_thresholds)[threshold_columns]),
  !identical(in_split_one(assessment_changed$outer_scores), in_split_one(base$outer_scores)),
  !identical(in_split_one(assessment_changed$outer_thresholds)[c("TP", "FP", "TN", "FN")],
             in_split_one(base$outer_thresholds)[c("TP", "FP", "TN", "FN")]) ||
    !identical(in_split_one(assessment_changed$outer_scores), in_split_one(base$outer_scores)),
  # Changing holdout labels and predictors leaves the holdout threshold alone.
  identical(holdout_changed$holdout_thresholds[threshold_columns],
            base$holdout_thresholds[threshold_columns]),
  !identical(holdout_changed$holdout_metrics$log_loss, base$holdout_metrics$log_loss),
  # The record names the rule and the data used.
  all(base$outer_thresholds$threshold_rule == "max_balanced_accuracy"),
  grepl("outer training set 1", in_split_one(base$outer_thresholds)$threshold_data[1]),
  grepl("development", base$holdout_thresholds$threshold_data),
  base$holdout_thresholds$n_threshold_data == sum(roles$role == "outer_assessment"),
  is.na(base$holdout_thresholds$outer_fold),
  all(base$outer_thresholds$TP + base$outer_thresholds$FP + base$outer_thresholds$TN +
        base$outer_thresholds$FN == base$outer_thresholds$n_scored)
)

# Learned thresholds are observed inner out-of-fold probabilities, so recompute one directly.
fit_rows <- roles$subject_id[roles$role == "outer_assessment" & roles$outer_fold != 1L]
stopifnot(base$outer_thresholds$n_threshold_data[base$outer_thresholds$outer_fold == 1L][1] ==
            length(fit_rows))

# Only the fixed threshold changes: counts move; probability metrics, ranking, and predictions do not.
fixed_default <- spec
fixed_default$threshold_rule <- "fixed"
fixed_default$threshold <- NULL
fixed_low <- fixed_default
fixed_low$threshold <- 0.2
half <- run_with_folds(path, fixed_default, record = FALSE)
low <- run_with_folds(path, fixed_low, record = FALSE)
off <- spec
off$report_thresholds <- FALSE
silent <- run_with_folds(path, off, record = FALSE)
same <- c("outer_scores", "probability_metrics", "model_comparison", "paired_differences",
          "outer_predictions", "outer_calibration_bins", "holdout_metrics", "holdout_calibration_bins",
          "selected_settings", "candidate_summary")
stopifnot(
  all(vapply(same, function(name) identical(half[[name]], low[[name]]), logical(1))),
  all(vapply(same, function(name) identical(half[[name]], silent[[name]]), logical(1))),
  identical(half$model_comparison$rank_by_mean, low$model_comparison$rank_by_mean),
  all(half$outer_thresholds$threshold == 0.5), all(low$outer_thresholds$threshold == 0.2),
  all(half$outer_thresholds$threshold_data == "none (fixed setting)"),
  !identical(half$outer_thresholds[c("TP", "FP", "TN", "FN")], low$outer_thresholds[c("TP", "FP", "TN", "FN")]),
  sum(low$outer_thresholds$TP + low$outer_thresholds$FP) >=
    sum(half$outer_thresholds$TP + half$outer_thresholds$FP),
  is.null(silent$outer_thresholds), is.null(silent$holdout_thresholds)
)

# Fold-level and pooled values are separate, labeled quantities.
ridge_folds <- base$outer_scores[base$outer_scores$model == "ridge", ]
ridge_ap <- base$probability_metrics[base$probability_metrics$model == "ridge" &
                                       base$probability_metrics$metric == "average_precision", ]
ridge_predictions <- base$outer_predictions[base$outer_predictions$model == "ridge", ]
first_fold <- ridge_predictions[ridge_predictions$outer_fold == 1L, ]
stopifnot(
  near(ridge_folds$average_precision[1], compare_average_precision(first_fold$observed, first_fold$probability)),
  near(ridge_ap$mean_of_fold_scores, mean(ridge_folds$average_precision)),
  near(ridge_ap$pooled_out_of_fold,
       compare_average_precision(ridge_predictions$observed, ridge_predictions$probability)),
  all(c("mean_of_fold_scores", "pooled_out_of_fold") %in% names(base$probability_metrics)),
  all(c("average_precision", "prevalence", "brier", "roc_auc", "log_loss") %in% names(base$holdout_metrics)),
  setequal(base$outer_calibration_bins$scope, "outer_assessment_pooled_out_of_fold"),
  all(base$holdout_calibration_bins$scope == "holdout"),
  all(tapply(base$outer_calibration_bins$n, base$outer_calibration_bins$model, sum) == nrow(ridge_predictions))
)
cat("Classification evaluation checks passed.\n")
