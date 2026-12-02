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
    classification = "data/examples/classification.csv",
    responders = "data/examples/responders.csv",
    paired_binary = "data/examples/paired_binary.csv",
    regression = "data/examples/regression.csv",
    method_comparison = "data/examples/method_comparison.csv"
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
      data = "endpoint", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "one_way_anova", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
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
      data = "endpoint", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "kruskal_dunn", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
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
      data = "endpoint", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "wilcoxon_rank_sum", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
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
      data = "visits", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "paired_t_test", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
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
      data = "visits", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "wilcoxon_signed_rank", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "value", group = "treatment", time = "visit",
      group_level = "Control", # Options: "Control", "Low", "High".
      visits = c("Week 8", "Baseline"), # Options: two of "Baseline", "Week 4", "Week 8".
      alternative = "two.sided",
      annotate = TRUE,
      notes = ""
    ),

    # ---- Welch t-test ----
    # groups: two labels from the CSV; first minus second sets the direction.
    # Other groups are excluded and reported.
    # alternative: "two.sided" (default), "greater" (first > second), or "less".
    # confidence: proportion, default 0.95. annotate: TRUE (default) or FALSE.
    endpoint_welch = list(
      data = "endpoint", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "welch_t_test", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "value", group = "treatment",
      groups = c("High", "Control"),
      alternative = "two.sided",
      confidence = 0.95,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Welch ANOVA (omnibus only) ----
    # group_levels: three or more labels in display order. No pairwise tests.
    # annotate: TRUE (default) or FALSE.
    endpoint_welch_anova = list(
      data = "endpoint", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "welch_anova", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "value", group = "treatment",
      group_levels = c("Control", "Low", "High"),
      annotate = TRUE,
      notes = ""
    ),

    # ---- Fisher exact test ----
    # groups: two labels; the odds ratio is event odds in the first group
    # divided by event odds in the second. event: the outcome label counted
    # as the event (the outcome must have exactly one other label).
    # alternative: "two.sided" (default), "greater", or "less".
    # confidence: proportion, default 0.95. annotate: TRUE (default) or FALSE.
    responders_fisher = list(
      data = "responders", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "fisher_exact", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "response", group = "treatment",
      groups = c("High", "Control"),
      event = "Yes",
      alternative = "two.sided",
      confidence = 0.95,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Exact McNemar test ----
    # group_level: one group label. visits: two visit labels; the discordant
    # pairs are counted by which visit has the event. Set event and non_event
    # to the two outcome labels, even if only one occurs.
    # annotate: TRUE (default) or FALSE. The test is always two-sided.
    paired_binary_mcnemar = list(
      data = "paired_binary", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "mcnemar_exact", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "response", group = "treatment", time = "visit",
      group_level = "High", # Options: "Control", "High".
      visits = c("Week 8", "Baseline"), # Options: two of "Baseline", "Week 4", "Week 8".
      event = "Yes", non_event = "No",
      annotate = TRUE,
      notes = ""
    ),

    # ---- Spearman correlation ----
    # x and y: exact headers of two numeric columns on the same subject.
    # confidence: proportion for the percentile bootstrap interval, default 0.95.
    # bootstrap_replicates: whole number of at least 100, default 2000.
    # seed: one integer that fixes the bootstrap. annotate: TRUE (default) or FALSE.
    measurements_spearman = list(
      data = "classification", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "spearman_correlation", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", x = "measurement_a", y = "measurement_b",
      confidence = 0.95,
      bootstrap_replicates = 2000L,
      seed = 8123L,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Linear regression ----
    # predictor: one column. covariates: adjustment columns, or NULL. Columns
    # named in categorical_levels are categorical with levels in order and the
    # first level as the reference; all other model columns must be numeric.
    # confidence: proportion, default 0.95. annotate: TRUE (default) or FALSE.
    regression_linear = list(
      data = "regression", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "linear_regression", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "value",
      predictor = "treatment", covariates = c("age", "sex"),
      categorical_levels = list(treatment = c("Control", "Low", "High"), sex = c("F", "M")),
      confidence = 0.95,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Logistic regression ----
    # Same predictor, covariates, and categorical_levels settings as linear
    # regression. event and non_event: the two outcome labels (required).
    # Needs the lpSolve package. Fails with an explanation on separation.
    classification_logistic = list(
      data = "classification", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "logistic_regression", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "response",
      event = "Yes", non_event = "No",
      predictor = "measurement_a", covariates = "measurement_b",
      categorical_levels = NULL,
      confidence = 0.95,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Pearson correlation ----
    # x and y: exact headers of two numeric columns on the same subject.
    # confidence: proportion, default 0.95. annotate: TRUE (default) or FALSE.
    measurements_pearson = list(
      data = "classification", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "pearson_correlation", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", x = "measurement_a", y = "measurement_b",
      confidence = 0.95,
      annotate = TRUE,
      notes = ""
    ),

    # ---- Bland-Altman agreement ----
    # first and second: exact headers of two numeric columns in the same units.
    # The difference is first minus second. Limits are bias +/- 1.96 SD.
    # annotate: TRUE (default) or FALSE.
    methods_agreement = list(
      data = "method_comparison", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "bland_altman", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", first = "device_a", second = "device_b",
      annotate = TRUE,
      notes = ""
    ),

    # ---- Chi-square test of independence ----
    # row and column: exact headers of two categorical columns. row_levels and
    # column_levels: level order, or NULL to sort observed values. No continuity
    # correction; use fisher_exact for sparse 2x2 data. annotate: TRUE (default) or FALSE.
    responders_chisq = list(
      data = "responders", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "chi_square_independence", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", row = "treatment", column = "response",
      row_levels = c("Control", "Low", "High"),
      column_levels = c("No", "Yes"),
      annotate = TRUE,
      notes = ""
    ),

    # ---- Repeated measures ----
    # Set group_levels and time_levels in display order. contrast compares
    # the first group minus the second at contrast_visit. confidence is a
    # proportion. Use notes for optional methods text.
    visits = list(
      data = "visits", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "repeated_measures", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "value", group = "treatment", time = "visit",
      group_levels = c("Control", "Low", "High"),
      time_levels = c("Baseline", "Week 4", "Week 8"),
      contrast = c("High", "Control"), # Options: two group levels; first minus second.
      contrast_visit = "Week 8", # Options: "Baseline", "Week 4", "Week 8".
      confidence = 0.95,
      notes = ""
    ),

    # ---- Classification model comparison (nested cross-validation) ----
    # Compares models on the same outer assessment subjects; tunes each inside
    # every outer training set. The outcome needs two labels; predictors are numeric.
    # models: at least two of "ridge", "elastic_net", "pca_lda", "decision_tree",
    #   "random_forest", "boosted_tree", "neural_network"; default the first three.
    #   Tuning settings for the last four are in classification_compare_extended.
    # outer_folds, inner_folds: whole numbers of at least 2; defaults 5 and 4.
    # site: NULL (default) or a column; stratifies by site and outcome.
    # holdout: 0 (default, none) or a proportion kept out of tuning and model choice.
    # ridge_lambda: positive penalties. elastic_net_alpha: values in (0, 1];
    #   elastic_net_lambda: positive penalties. pca_components: whole numbers up to
    #   the number of predictors and the rank of each fitting set.
    # metric: "roc_auc" (default) or "log_loss". selection: "best_mean" (default)
    #   or "most_fold_wins". Ties go to the simpler setting.
    # overrides: NULL (default) or a predeclared setting per model with a reason, e.g.
    #   list(ridge = list(lambda = 10, reason = "Fixed penalty set before analysis")),
    #   list(elastic_net = list(alpha = 0.5, lambda = 0.1, reason = "...")),
    #   list(pca_lda = list(components = 2, reason = "...")). Each value must be in its grid.
    # calibration_bins: whole number of at least 2 (default 10); equal-width probability bins.
    # report_thresholds: FALSE (default) or TRUE; adds confusion counts and rates per outer fold
    #   and for the holdout. Ranking still uses metric. See classification_compare_extended.
    classification_compare = list(
      data = "classification", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "classification_compare", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "response", positive = "Yes",
      predictors = c("measurement_a", "measurement_b", "measurement_c"),
      site = NULL,
      models = c("ridge", "elastic_net", "pca_lda"),
      seed = 6100L, outer_folds = 5L, inner_folds = 4L, holdout = 0.2,
      ridge_lambda = c(0.001, 0.01, 0.1, 1, 10, 15),
      elastic_net_alpha = c(0.25, 0.5, 0.75),
      elastic_net_lambda = c(0.001, 0.01, 0.1, 1),
      pca_components = c(1, 2, 3),
      metric = "roc_auc",
      selection = "best_mean",
      overrides = NULL,
      notes = ""
    ),

    # ---- Classification comparison with tree, forest, boosting, and network models ----
    # Same design as classification_compare; this example adds the four newer models to
    # ridge with small grids. Omitted grids use the defaults in docs/classification_compare.md.
    # tree_cp: values in (0, 1]; tree_maxdepth: whole numbers 1 to 30. Ties: larger cp, then
    #   smaller depth.
    # forest_mtry: whole numbers up to the number of predictors; forest_trees: fixed tree count;
    #   threads: 1 by default for reproducible runs. Ties: smaller mtry.
    # boost_max_depth, boost_nrounds: whole numbers; boost_learning_rate: values in (0, 1].
    #   Each candidate runs exactly its rounds (no early stopping). Ties: smaller depth, fewer
    #   rounds, smaller learning rate.
    # nn_hidden_units: whole numbers; nn_decay: positive weight decay; nn_maxit: fixed maximum
    #   iterations. A fit that has not converged is recorded and cannot be chosen; raise nn_maxit
    #   or change the grid if no setting converges. Ties: fewer units, then larger decay.
    # overrides use each model's parameter names, e.g.
    #   list(decision_tree = list(cp = 0.05, maxdepth = 2, reason = "..."))
    #   list(neural_network = list(hidden_units = 2, decay = 0.1, reason = "...")).
    # report_thresholds: TRUE adds TP, FP, TN, FN, sensitivity, specificity, precision, and
    #   balanced accuracy at a probability threshold (positive when probability >= threshold).
    # threshold_rule: "fixed" (default) uses threshold; "max_balanced_accuracy" learns it inside each
    #   outer split from inner out-of-fold predictions (holdout: from development predictions only).
    # threshold: NULL (0.5) or a probability from 0 to 1; ignored by "max_balanced_accuracy".
    # calibration_bins: whole number of at least 2 (default 10).
    classification_compare_extended = list(
      data = "classification", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "classification_compare", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
      id = "subject_id", outcome = "response", positive = "Yes",
      predictors = c("measurement_a", "measurement_b", "measurement_c"),
      site = NULL,
      models = c("ridge", "decision_tree", "random_forest", "boosted_tree", "neural_network"),
      seed = 6200L, outer_folds = 3L, inner_folds = 3L, holdout = 0.2,
      ridge_lambda = c(0.1, 1, 10),
      tree_cp = c(0.05, 0.01), tree_maxdepth = c(2, 4),
      forest_mtry = c(1, 2), forest_trees = 100L, threads = 1L,
      boost_max_depth = c(2, 3), boost_learning_rate = c(0.1, 0.3), boost_nrounds = c(20, 40),
      nn_hidden_units = c(2, 4), nn_decay = c(0.1, 0.01), nn_maxit = 500L,
      report_thresholds = TRUE,
      threshold_rule = "max_balanced_accuracy", # Options: "fixed", "max_balanced_accuracy".
      threshold = 0.5, # Used only by "fixed".
      calibration_bins = 5L,
      metric = "roc_auc",
      selection = "best_mean",
      overrides = NULL,
      notes = ""
    ),

    # ---- Ridge logistic regression ----
    # Choose the positive class and numeric predictor columns. Tune lambda on
    # the training folds. Use NULL for automatic selection, or choose a grid
    # value and explain the override in override_reason.
    ridge = list(
      data = "classification", # Options: "endpoint", "visits", "classification", "responders", "paired_binary", "regression", "method_comparison".
      method = "ridge_logistic", # Options: "one_way_anova", "kruskal_dunn", "wilcoxon_rank_sum", "paired_t_test", "wilcoxon_signed_rank", "welch_t_test", "welch_anova", "fisher_exact", "mcnemar_exact", "spearman_correlation", "pearson_correlation", "bland_altman", "linear_regression", "logistic_regression", "chi_square_independence", "repeated_measures", "ridge_logistic", "classification_compare".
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
  source("r/classification_compare.R")
  source("r/common_helpers.R")
  source("r/independent_analysis.R")
  source("r/paired_analysis.R")
  source("r/correlation_analysis.R")
  source("r/regression_analysis.R")
  source("r/categorical_analysis.R")
  source("r/study_report.R")
  source("r/run_study.R")
  args <- commandArgs(trailingOnly = TRUE) # Optional analysis names, e.g. visits.
  selected_analyses <- names(study$analyses)
  if (length(args) > 0L) {
    selected_analyses <- args
  }
  run_study(study, analyses = selected_analyses)
}
