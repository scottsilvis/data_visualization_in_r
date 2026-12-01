# study_analysis.R
# Purpose: Validate one dataset, fit the selected model, and prepare its outputs.
# Input: One CSV path and one named analysis list from 00_run.R.
# Output: Tables, plot objects, annotation text, and a methods paragraph.

# ---- Prepare and validate data ----

# path: one string with the input CSV path.
# spec: analysis list containing exact CSV headers and ordered factor levels.
# Returns the observed data frame and counts for the results and methods.
prepare_study_data <- function(path, spec) {
  columns <- c(spec$id, spec$outcome, spec$group, spec$time)
  expected_column_count <- 3L
  if (spec$method == "repeated_measures") {
    expected_column_count <- 4L
  }
  if (length(columns) != expected_column_count) {
    stop("Set the ID, outcome, and group columns, plus time for repeated measures.")
  }
  if (anyDuplicated(columns)) stop("Column roles must use distinct columns.")
  raw <- readr::read_csv(
    path, col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  if (nrow(readr::problems(raw))) stop("CSV has parsing problems.")
  if (!all(columns %in% names(raw))) {
    stop("Missing columns: ", paste(setdiff(columns, names(raw)), collapse = ", "))
  }
  data <- as.data.frame(raw[columns])
  names(data) <- c("id", "value", "group", if (!is.null(spec$time)) "time")
  keys <- setdiff(names(data), "value")
  if (anyNA(data[keys])) stop("ID, group, and visit values must be present.")
  key <- if ("time" %in% keys) c("id", "time") else "id"
  if (anyDuplicated(data[key])) stop("Repeated observation keys: ", paste(key, collapse = " + "))
  if (anyDuplicated(unique(data[c("id", "group")])$id)) {
    stop("Each subject must belong to a single group.")
  }
  # Two-group workflows analyze only the chosen groups and report the rest.
  excluded <- NULL
  group_levels <- spec$group_levels
  if (spec$method %in% c("wilcoxon_rank_sum", "welch_t_test")) {
    selected <- select_two_groups(spec$groups, data$group)
    excluded <- excluded_group_table(data, selected)
    data <- data[data$group %in% selected, , drop = FALSE]
    group_levels <- selected
  }
  value <- suppressWarnings(as.numeric(data$value))
  if (any(!is.na(data$value) & !is.finite(value))) stop("Outcomes must be finite numbers or missing.")
  data$value <- value
  data$group <- declared_factor(data$group, group_levels, "group")
  if ("time" %in% keys) data$time <- declared_factor(data$time, spec$time_levels, "visit")
  observed <- data[!is.na(data$value), , drop = FALSE]
  counts <- as.data.frame(table(
    if ("time" %in% keys) observed[c("group", "time")] else observed["group"]
  ))
  names(counts)[ncol(counts)] <- "n"
  if (any(counts$n < 2)) stop("At least two observed outcomes are required per group or group–visit cell.")
  list(
    data = observed, counts = counts, input_rows = nrow(data),
    missing = sum(is.na(data$value)), subjects = length(unique(observed$id)),
    input_subjects = length(unique(data$id)), excluded = excluded,
    absent_visits = if ("time" %in% keys) length(unique(data$id)) * length(spec$time_levels) -
      nrow(data) else 0L
  )
}

# values and levels: character vectors. role: one descriptive string.
# Returns a factor whose level order follows the study settings.
declared_factor <- function(values, levels, role) {
  if (length(levels) < 2 || anyNA(levels) || anyDuplicated(levels) ||
      !all(values %in% levels)) {
    stop("Declare at least two unique ", role, " levels covering all observed values.")
  }
  factor(values, levels = levels)
}

# groups: character vector of two distinct group labels in comparison order
# (first minus second). observed_groups: character vector of group labels in the CSV.
# Returns groups after checking that both occur in the data.
select_two_groups <- function(groups, observed_groups) {
  if (!is.character(groups) || length(groups) != 2L || anyDuplicated(groups) || anyNA(groups)) {
    stop("Set groups to two distinct group labels; the first minus the second sets the direction.")
  }
  if (!all(groups %in% observed_groups)) {
    stop("Selected groups not found in the data: ", paste(setdiff(groups, observed_groups), collapse = ", "))
  }
  groups
}

# data: data frame of all input rows (character id, value, group).
# selected: the two chosen group labels.
# Returns one row per excluded group with its input and observed row counts
# (zero rows when nothing is excluded).
excluded_group_table <- function(data, selected) {
  other <- data[!data$group %in% selected, , drop = FALSE]
  groups <- unique(other$group)
  data.frame(
    group = groups,
    input_rows = vapply(groups, function(g) sum(other$group == g), integer(1)),
    observed_rows = vapply(groups, function(g) sum(other$group == g & !is.na(other$value)), integer(1)),
    row.names = NULL
  )
}

# row: one comparison-table row. Returns a printable figure caption.
comparison_label <- function(row) {
  sprintf("%s: %.3g (CI %.3g to %.3g), p %s",
          row$contrast, row$estimate, row$lower, row$upper,
          format.pval(row$p_value, digits = 3, eps = 0.001))
}

# ---- Run one analysis ----

# path: one CSV path string. spec: one named analysis list.
# Returns a named list containing tables, plots, and report text.
run_analysis <- function(path, spec) {
  if (identical(spec$method, "ridge_logistic")) return(run_ridge(path, spec))
  if (identical(spec$method, "classification_compare")) return(run_classification_compare(path, spec))
  if (spec$method %in% c("paired_t_test", "wilcoxon_signed_rank")) return(run_paired(path, spec))
  if (identical(spec$method, "mcnemar_exact")) return(run_mcnemar(path, spec))
  if (identical(spec$method, "fisher_exact")) return(run_fisher(path, spec))
  if (identical(spec$method, "spearman_correlation")) return(run_spearman(path, spec))
  if (identical(spec$method, "pearson_correlation")) return(run_pearson(path, spec))
  if (identical(spec$method, "bland_altman")) return(run_bland_altman(path, spec))
  if (identical(spec$method, "linear_regression")) return(run_linear(path, spec))
  if (identical(spec$method, "logistic_regression")) return(run_logistic(path, spec))
  if (identical(spec$method, "chi_square_independence")) return(run_chisq(path, spec))
  # Rank-based and omnibus-only methods have no confidence level.
  if (!spec$method %in% c("kruskal_dunn", "wilcoxon_rank_sum", "welch_anova") &&
      (length(spec$confidence) != 1L || !is.numeric(spec$confidence) ||
       !is.finite(spec$confidence) || spec$confidence <= 0 || spec$confidence >= 1)) {
    stop("Set confidence to a number between zero and one.")
  }
  workflow <- switch(spec$method,
    one_way_anova = fit_anova,
    kruskal_dunn = fit_kruskal_dunn,
    wilcoxon_rank_sum = fit_wilcoxon,
    welch_t_test = fit_welch_t,
    welch_anova = fit_welch_anova,
    repeated_measures = fit_repeated,
    stop("Unknown method: ", spec$method)
  )
  input <- prepare_study_data(path, spec)
  result <- workflow(input$data, spec)
  plot <- result$plot + ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(y = spec$outcome, x = NULL, caption = result$annotation) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
  result$plot <- plot
  result$tables <- c(list(observations = input$counts), result$tables)
  if (!is.null(input$excluded)) result$tables$excluded_groups <- input$excluded
  result$methods <- paste(
    result$methods,
    sprintf("The analysis included %d observed measurements from %d of %d subjects. %d input rows had missing outcomes.",
            nrow(input$data), input$subjects, input$input_subjects, input$missing),
    if (!is.null(input$excluded)) excluded_sentence(input$excluded),
    if (spec$method == "repeated_measures") sprintf(
      "There were %d subject–visit combinations without an input row.", input$absent_visits
    ) else "",
    if (is.null(spec$notes)) "" else spec$notes
  )
  result
}

# ---- Independent-group analysis ----

# data: prepared data frame with one row per subject and columns id, value,
# and group. spec supplies confidence and the optional figure annotation.
fit_anova <- function(data, spec) {
  fit <- stats::aov(value ~ group, data = data)
  if (stats::deviance(fit) <= .Machine$double.eps) stop("No residual variation for ANOVA.")
  anova <- summary(fit)[[1]]
  omnibus <- data.frame(
    term = trimws(rownames(anova)), df = anova[["Df"]],
    sum_squares = anova[["Sum Sq"]], mean_square = anova[["Mean Sq"]],
    f_statistic = anova[["F value"]], p_value = anova[["Pr(>F)"]]
  )
  means <- emmeans::emmeans(fit, "group")
  pairwise <- as.data.frame(summary(
    emmeans::contrast(means, "revpairwise", adjust = "tukey"),
    infer = c(TRUE, TRUE), level = spec$confidence
  ))
  comparisons <- comparison_table(pairwise, "tukey")
  annotation <- NULL
  if (!is.null(spec$annotate)) {
    selected <- match(spec$annotate, comparisons$contrast)
    if (anyNA(selected)) stop("Unknown annotation contrast: ", spec$annotate)
    annotation <- comparison_label(comparisons[selected, , drop = FALSE])
  }

  plot <- ggplot2::ggplot(data, ggplot2::aes(group, value, color = group)) +
    ggplot2::geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
    ggplot2::geom_point(position = ggplot2::position_jitter(width = 0.13, seed = 42),
                        show.legend = FALSE)
  list(
    tables = list(omnibus = omnibus, comparisons = comparisons),
    plot = plot, annotation = annotation, diagnostic = diagnostic_plot(fit),
    methods = sprintf(paste(
      "%s was compared across %d independent groups using one-way ANOVA.",
      "All pairwise differences in group means were estimated using Tukey's procedure",
      "with simultaneous %g%% confidence intervals and Tukey-adjusted p-values."
    ), spec$outcome, nlevels(data$group), spec$confidence * 100)
  )
}

# ---- Independent-group rank analysis ----

# data: prepared data frame with one row per subject and columns id, value,
# and group. spec supplies p_adjust (one stats::p.adjust method name) and the
# optional figure annotation (one contrast label or NULL).
# Returns tables (omnibus, comparisons), plot, annotation, and methods text.
fit_kruskal_dunn <- function(data, spec) {
  p_adjust <- spec$p_adjust
  if (is.null(p_adjust)) p_adjust <- "holm"
  if (length(p_adjust) != 1L || !p_adjust %in% stats::p.adjust.methods) {
    stop("Set p_adjust to one of: ", paste(stats::p.adjust.methods, collapse = ", "))
  }
  if (length(unique(data$value)) < 2L) stop("No variation in outcomes for Kruskal-Wallis.")

  test <- stats::kruskal.test(value ~ group, data = data)
  omnibus <- data.frame(
    test = "Kruskal-Wallis", n = nrow(data), groups = nlevels(data$group),
    statistic = unname(test$statistic), df = unname(test$parameter),
    p_value = test$p.value
  )
  comparisons <- dunn_table(data, p_adjust)

  annotation <- NULL
  if (!is.null(spec$annotate)) {
    selected <- match(spec$annotate, comparisons$contrast)
    if (length(spec$annotate) != 1L || anyNA(selected)) {
      stop("Unknown annotation contrast: ", paste(spec$annotate, collapse = ", "))
    }
    annotation <- dunn_label(comparisons[selected, , drop = FALSE])
  }

  plot <- ggplot2::ggplot(data, ggplot2::aes(group, value, color = group)) +
    ggplot2::geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
    ggplot2::geom_point(position = ggplot2::position_jitter(width = 0.13, seed = 42),
                        show.legend = FALSE)
  list(
    tables = list(omnibus = omnibus, comparisons = comparisons),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = sprintf(paste(
      "%s was compared across %d independent groups using the Kruskal-Wallis rank-sum test",
      "(tie-corrected).",
      "Dunn's z tests, based on the pooled ranks and a tie-corrected variance, were",
      "calculated for all %d pairwise comparisons.",
      "Two-sided p-values were adjusted with the %s method across this family of all",
      "pairwise comparisons in the analysis."
    ), spec$outcome, nlevels(data$group), choose(nlevels(data$group), 2L), p_adjust)
  )
}

# data: data frame with numeric value and factor group (levels in display order).
# p_adjust: one stats::p.adjust method name.
# Returns one row per pair, labelled "later level - earlier level", with the
# mean-rank difference, Dunn z statistic, raw two-sided p-value, and adjusted p-value.
dunn_table <- function(data, p_adjust) {
  ranks <- rank(data$value)
  total <- length(ranks)
  group_sizes <- table(data$group)
  mean_ranks <- tapply(ranks, data$group, mean)
  tie_sizes <- table(data$value)
  tie_correction <- sum(tie_sizes^3 - tie_sizes) / (12 * (total - 1))
  rank_variance <- total * (total + 1) / 12 - tie_correction

  group_names <- levels(data$group)
  rows <- list()
  # Pair order matches emmeans "revpairwise": Low - Control, High - Control, High - Low.
  for (first in seq_along(group_names)[-1L]) {
    for (second in seq_len(first - 1L)) {
      first_name <- group_names[first]
      second_name <- group_names[second]
      standard_error <- sqrt(rank_variance *
        (1 / group_sizes[[first_name]] + 1 / group_sizes[[second_name]]))
      rank_difference <- mean_ranks[[first_name]] - mean_ranks[[second_name]]
      rows[[length(rows) + 1L]] <- data.frame(
        contrast = paste(first_name, "-", second_name),
        mean_rank_difference = rank_difference,
        z_statistic = rank_difference / standard_error
      )
    }
  }
  comparisons <- do.call(rbind, rows)
  comparisons$p_value <- 2 * stats::pnorm(-abs(comparisons$z_statistic))
  comparisons$p_adjusted <- stats::p.adjust(comparisons$p_value, method = p_adjust)
  comparisons$adjustment <- p_adjust
  comparisons$family <- "all pairwise comparisons"
  comparisons
}

# row: one comparison-table row from dunn_table(). Returns a figure caption.
dunn_label <- function(row) {
  sprintf("%s: Dunn z %.3g, raw p %s, %s-adjusted p %s",
          row$contrast, row$z_statistic,
          format.pval(row$p_value, digits = 3, eps = 0.001), row$adjustment,
          format.pval(row$p_adjusted, digits = 3, eps = 0.001))
}

# ---- Two-group rank-sum analysis ----

# excluded: data frame from excluded_group_table(). Returns one methods sentence.
excluded_sentence <- function(excluded) {
  if (nrow(excluded) == 0L) return("No other groups were present in the input.")
  details <- sprintf("%s (%d input rows, %d observed)", excluded$group,
                     excluded$input_rows, excluded$observed_rows)
  paste0("Rows from other groups were excluded and not analyzed: ", paste(details, collapse = "; "), ".")
}

# data: prepared data frame with columns id, value, and a two-level factor group
# whose level order is the comparison order. spec supplies alternative
# (default "two.sided") and annotate (TRUE or FALSE, default TRUE).
# Returns tables (comparisons), plot, annotation, and methods text.
fit_wilcoxon <- function(data, spec) {
  alternative <- spec$alternative
  if (is.null(alternative)) alternative <- "two.sided"
  if (length(alternative) != 1L || !alternative %in% c("two.sided", "less", "greater")) {
    stop("Set alternative to \"two.sided\", \"less\", or \"greater\".")
  }
  annotate <- spec$annotate
  if (is.null(annotate)) annotate <- TRUE
  if (!isTRUE(annotate) && !isFALSE(annotate)) stop("Set annotate to TRUE or FALSE.")
  if (length(unique(data$value)) < 2L) stop("No variation in outcomes for the rank-sum test.")

  first <- levels(data$group)[1]
  second <- levels(data$group)[2]
  first_values <- data$value[data$group == first]
  second_values <- data$value[data$group == second]
  # Normal approximation with tie correction (exact = FALSE) and continuity correction.
  test <- stats::wilcox.test(first_values, second_values, alternative = alternative,
                             exact = FALSE, correct = TRUE)
  comparisons <- data.frame(
    comparison = paste(first, "-", second), group_1 = first, group_2 = second,
    n_group_1 = length(first_values), n_group_2 = length(second_values),
    w_statistic = unname(test$statistic), p_value = test$p.value,
    alternative = alternative, continuity_correction = TRUE, exact = FALSE
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("%s: W %.3g, p %s (%s)", comparisons$comparison,
                          comparisons$w_statistic,
                          format.pval(comparisons$p_value, digits = 3, eps = 0.001), alternative)
  }
  plot <- ggplot2::ggplot(data, ggplot2::aes(group, value, color = group)) +
    ggplot2::geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
    ggplot2::geom_point(position = ggplot2::position_jitter(width = 0.13, seed = 42),
                        show.legend = FALSE)
  hypothesis <- switch(alternative,
    two.sided = "the distributions of the two groups differ by a location shift",
    greater = sprintf("values in %s tend to be greater than values in %s", first, second),
    less = sprintf("values in %s tend to be less than values in %s", first, second))
  list(
    tables = list(comparisons = comparisons),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = sprintf(paste(
      "%s was compared between %s (n = %d) and %s (n = %d) using the Wilcoxon rank-sum",
      "(Mann-Whitney) test from stats::wilcox.test(). The comparison direction is %s;",
      "W is the rank sum of %s minus its minimum possible value.",
      "P-values use the normal approximation with a tie correction, and a continuity",
      "correction was applied. The alternative hypothesis was that %s (%s)."
    ), spec$outcome, first, length(first_values), second, length(second_values),
    comparisons$comparison, first, hypothesis, alternative)
  )
}

# ---- Repeated-measures analysis ----

# data: prepared data frame with columns id, value, group, and time.
# spec supplies the two groups, visit, and confidence for the planned contrast.
fit_repeated <- function(data, spec) {
  if (length(spec$contrast) != 2L || anyDuplicated(spec$contrast) ||
      !all(spec$contrast %in% levels(data$group)) ||
      length(spec$contrast_visit) != 1L || !spec$contrast_visit %in% levels(data$time)) {
    stop("Set contrast to two distinct treatment groups and contrast_visit to a declared visit.")
  }
  if (!any(table(data$id) > 1L)) stop("Repeated measures require observations at multiple visits per subject.")
  fit <- nlme::lme(value ~ group * time, random = ~1 | id, data = data, method = "REML")
  means <- emmeans::emmeans(fit, ~ group | time)
  means_table <- as.data.frame(confint(means, level = spec$confidence))
  visit_means <- means[as.data.frame(means)$time == spec$contrast_visit]
  # The contrast uses +1 for the first group and -1 for the second.
  weights <- as.numeric(levels(data$group) == spec$contrast[1]) -
    as.numeric(levels(data$group) == spec$contrast[2])
  contrast_name <- paste(spec$contrast, collapse = " - ")
  contrast <- emmeans::contrast(visit_means, setNames(list(weights), contrast_name))
  comparisons <- comparison_table(
    as.data.frame(summary(contrast, infer = c(TRUE, TRUE), level = spec$confidence)), "none"
  )
  comparisons$visit <- spec$contrast_visit
  means_table$time <- factor(means_table$time, levels = levels(data$time))

  plot <- ggplot2::ggplot(data, ggplot2::aes(time, value, color = group)) +
    ggplot2::geom_line(ggplot2::aes(group = id), alpha = 0.15) +
    ggplot2::geom_line(data = means_table, ggplot2::aes(y = emmean, group = group), linewidth = 1) +
    ggplot2::geom_point(data = means_table, ggplot2::aes(y = emmean), size = 2)
  list(
    tables = list(estimated_means = means_table, comparisons = comparisons),
    plot = plot,
    annotation = paste0(spec$contrast_visit, " | ", comparison_label(comparisons)),
    diagnostic = diagnostic_plot(fit),
    methods = sprintf(paste(
      "%s was analyzed using a linear mixed-effects model fitted by restricted maximum likelihood.",
      "Treatment, visit (categorical), and their interaction were fixed effects.",
      "The model included a subject-specific random intercept.",
      "The planned contrast was %s at %s, with a %g%% confidence interval",
      "and no multiplicity adjustment for this single contrast."
    ), spec$outcome, contrast_name, spec$contrast_visit, spec$confidence * 100)
  )
}

# ---- Format model outputs ----

# summary: data frame from emmeans. adjustment: one method name string.
# Returns a data frame with the same column names for either workflow.
comparison_table <- function(summary, adjustment) {
  data.frame(
    contrast = summary$contrast, estimate = summary$estimate, se = summary$SE,
    df = summary$df, lower = summary$lower.CL, upper = summary$upper.CL,
    t_statistic = summary$t.ratio, p_value = summary$p.value, adjustment = adjustment
  )
}

# fit: an aov or lme model object. Returns a ggplot of residuals versus fitted values.
diagnostic_plot <- function(fit) {
  diagnostics <- data.frame(fitted = stats::fitted(fit), residual = stats::residuals(fit))
  ggplot2::ggplot(diagnostics, ggplot2::aes(fitted, residual)) +
    ggplot2::geom_hline(yintercept = 0, color = "grey60") +
    ggplot2::geom_point(alpha = 0.65) + ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(x = "Fitted value", y = "Residual")
}
