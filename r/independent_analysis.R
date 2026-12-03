# independent_analysis.R
# Purpose: Welch t-test, Welch ANOVA, and Fisher exact test for independent groups.
# Input: One CSV path and one named analysis list from 00_run.R.
# Output: Tables, plot, caption text, and methods prose in the run_analysis() format.
# Welch workflows are called from run_analysis(); Fisher has its own runner.

# ---- Welch t-test ----

# data: prepared data frame with numeric value and a two-level factor group whose
# level order is the comparison order (first minus second).
# spec supplies alternative, confidence, and annotate.
# Returns tables (group_summaries, comparisons), plot, annotation, and methods.
fit_welch_t <- function(data, spec) {
  alternative <- check_alternative(spec)
  confidence <- check_confidence(spec)
  annotate <- check_annotate(spec)
  if (nlevels(data$group) != 2L) stop("Welch t-test requires exactly two groups.")
  if (length(unique(data$value)) < 2L) stop("No variation in outcomes for the t-test.")

  first <- levels(data$group)[1]
  second <- levels(data$group)[2]
  first_values <- data$value[data$group == first]
  second_values <- data$value[data$group == second]
  test <- stats::t.test(first_values, second_values, alternative = alternative,
                        var.equal = FALSE, conf.level = confidence)
  comparisons <- data.frame(
    comparison = paste(first, "-", second), group_1 = first, group_2 = second,
    n_group_1 = length(first_values), n_group_2 = length(second_values),
    mean_difference = unname(test$estimate[1] - test$estimate[2]),
    lower = test$conf.int[1], upper = test$conf.int[2], confidence = confidence,
    t_statistic = unname(test$statistic), df = unname(test$parameter),
    p_value = test$p.value, alternative = alternative
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("%s: mean difference %.3g (CI %.3g to %.3g), t(%.3g) = %.3g, p %s (%s)",
                          comparisons$comparison, comparisons$mean_difference, comparisons$lower,
                          comparisons$upper, comparisons$df, comparisons$t_statistic,
                          format_p(comparisons$p_value), alternative)
  }
  list(
    tables = list(group_summaries = summarize_groups(data), comparisons = comparisons),
    summary_only = "observations",
    plot = group_plot(data), annotation = annotation, diagnostic = NULL,
    methods = sprintf(paste(
      "%s was compared between %s (n = %d) and %s (n = %d) using Welch's two-sample t-test",
      "(stats::t.test with var.equal = FALSE), which does not assume equal variances and uses",
      "Welch-Satterthwaite degrees of freedom. The reported difference is %s, with a %g%%",
      "confidence interval. The alternative hypothesis was that %s (%s)."
    ), spec$outcome, first, length(first_values), second, length(second_values),
    comparisons$comparison, confidence * 100,
    switch(alternative,
           two.sided = sprintf("the mean difference (%s minus %s) is not zero", first, second),
           greater = sprintf("the mean in %s is greater than the mean in %s", first, second),
           less = sprintf("the mean in %s is less than the mean in %s", first, second)),
    alternative)
  )
}

# ---- Welch ANOVA ----

# data: prepared data frame with numeric value and a factor group (three or more
# levels). spec supplies annotate. This workflow reports the omnibus test only.
# Returns tables (group_summaries, omnibus), plot, annotation, and methods.
fit_welch_anova <- function(data, spec) {
  annotate <- check_annotate(spec)
  if (nlevels(data$group) < 3L) {
    stop("Welch ANOVA requires three or more groups; use welch_t_test for two.")
  }
  if (length(unique(data$value)) < 2L) stop("No variation in outcomes for Welch ANOVA.")
  group_variance <- tapply(data$value, data$group, stats::var)
  if (any(group_variance == 0)) {
    stop("Welch ANOVA requires positive variance in each group.")
  }
  test <- stats::oneway.test(value ~ group, data = data, var.equal = FALSE)
  omnibus <- data.frame(
    test = "Welch ANOVA", n = nrow(data), groups = nlevels(data$group),
    f_statistic = unname(test$statistic), df_numerator = unname(test$parameter[1]),
    df_denominator = unname(test$parameter[2]), p_value = test$p.value
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("Welch F(%g, %.3g) = %.3g, p %s", omnibus$df_numerator,
                          omnibus$df_denominator, omnibus$f_statistic, format_p(omnibus$p_value))
  }
  list(
    tables = list(group_summaries = summarize_groups(data), omnibus = omnibus),
    summary_only = "observations",
    plot = group_plot(data), annotation = annotation, diagnostic = NULL,
    methods = sprintf(paste(
      "%s was compared across %d independent groups using Welch's one-way ANOVA",
      "(stats::oneway.test with var.equal = FALSE), which does not assume equal variances.",
      "This workflow reports the omnibus test only; no pairwise comparisons were performed."
    ), spec$outcome, nlevels(data$group))
  )
}

# ---- Fisher exact test ----

# path: one CSV path with one row per subject (id, group, binary outcome).
# spec: analysis list with id, outcome, group, groups (two labels; first is the
# numerator group), event (the outcome label counted as the event).
# Returns a list with counts (one row per selected group), accounting, excluded
# (other groups), and the non-event label.
prepare_binary_groups <- function(path, spec) {
  data <- read_study_csv(path, c(spec$id, spec$outcome, spec$group), c("id", "value", "group"))
  if (anyNA(data$id) || anyNA(data$group)) stop("ID and group values must be present.")
  if (anyDuplicated(data$id)) stop("Repeated observation keys: id")
  if (length(spec$event) != 1L || !is.character(spec$event)) stop("Set event to one outcome label.")
  selected <- select_two_groups(spec$groups, data$group)
  excluded <- excluded_group_table(data, selected)
  data <- data[data$group %in% selected, , drop = FALSE]

  analyzed <- data[!is.na(data$value), , drop = FALSE]
  non_event_labels <- setdiff(unique(analyzed$value), spec$event)
  if (length(non_event_labels) > 1L) {
    stop("The outcome must have two labels: the event and one other. Found: ",
         paste(unique(analyzed$value), collapse = ", "))
  }
  non_event <- if (length(non_event_labels)) non_event_labels else NA_character_
  counts <- data.frame(
    group = selected,
    event_count = vapply(selected, function(g) sum(analyzed$group == g & analyzed$value == spec$event), integer(1), USE.NAMES = FALSE),
    non_event_count = vapply(selected, function(g) sum(analyzed$group == g & analyzed$value != spec$event), integer(1), USE.NAMES = FALSE),
    row.names = NULL
  )
  counts$n <- counts$event_count + counts$non_event_count
  counts$event_proportion <- counts$event_count / counts$n
  accounting <- data.frame(
    group = selected,
    input_rows = vapply(selected, function(g) sum(data$group == g), integer(1), USE.NAMES = FALSE),
    missing_outcomes = vapply(selected, function(g) sum(data$group == g & is.na(data$value)), integer(1), USE.NAMES = FALSE),
    row.names = NULL
  )
  accounting$analyzed_rows <- accounting$input_rows - accounting$missing_outcomes
  list(counts = counts, accounting = accounting, excluded = excluded, non_event = non_event)
}

# path: one CSV path. spec: one named analysis list.
# Returns tables, plot, annotation, diagnostic (NULL), and methods.
run_fisher <- function(path, spec) {
  alternative <- check_alternative(spec)
  confidence <- check_confidence(spec)
  annotate <- check_annotate(spec)
  input <- prepare_binary_groups(path, spec)
  counts <- input$counts
  # Rows are the selected groups in order; columns are event, then non-event.
  table_2x2 <- matrix(c(counts$event_count, counts$non_event_count), nrow = 2L)
  if (any(rowSums(table_2x2) == 0) || any(colSums(table_2x2) == 0)) {
    stop("The 2x2 table has an empty margin (a group or outcome with no subjects), ",
         "so the odds ratio is undefined. Check the groups and event label.")
  }
  test <- stats::fisher.test(table_2x2, alternative = alternative, conf.int = TRUE,
                             conf.level = confidence)
  first <- counts$group[1]
  second <- counts$group[2]
  direction <- sprintf("odds of %s in %s / odds of %s in %s", spec$event, first, spec$event, second)
  comparisons <- data.frame(
    comparison = paste(first, "/", second), group_1 = first, group_2 = second,
    event = spec$event, non_event = input$non_event,
    odds_ratio = unname(test$estimate), lower = test$conf.int[1], upper = test$conf.int[2],
    confidence = confidence, p_value = test$p.value, alternative = alternative,
    odds_ratio_direction = direction
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("%s: conditional OR %.3g (CI %.3g to %.3g), exact p %s (%s)",
                          direction, comparisons$odds_ratio, comparisons$lower,
                          comparisons$upper, format_p(comparisons$p_value), alternative)
  }
  plot <- ggplot2::ggplot(counts, ggplot2::aes(group, event_proportion)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%d/%d", event_count, n)), vjust = -0.4) +
    ggplot2::scale_y_continuous(limits = c(0, 1.1), breaks = seq(0, 1, 0.25)) +
    ggplot2::labs(x = NULL)
  plot <- finish_plot(plot, paste("Proportion with", spec$event), annotation)

  total_missing <- sum(input$accounting$missing_outcomes)
  list(
    tables = c(
      list(contingency_table = counts, group_accounting = input$accounting,
           comparisons = comparisons),
      list(excluded_groups = input$excluded)
    ),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "The proportion of subjects with %s = %s was compared between %s (%d of %d) and %s",
        "(%d of %d) using Fisher's exact test (stats::fisher.test on the 2x2 table)."
      ), spec$outcome, spec$event, first, counts$event_count[1], counts$n[1],
      second, counts$event_count[2], counts$n[2]),
      sprintf(paste(
        "The odds ratio is the %s, estimated by the conditional maximum likelihood method with",
        "a %g%% exact confidence interval; zero cells can give an estimate of 0 or infinity.",
        "The alternative hypothesis was that the odds ratio %s (%s)."
      ), direction, confidence * 100,
      switch(alternative, two.sided = "differs from 1", greater = "is greater than 1",
             less = "is less than 1"), alternative),
      sprintf("%d analyzed subjects; %d rows with missing outcomes were excluded.",
              sum(counts$n), total_missing),
      excluded_sentence(input$excluded),
      spec$notes
    )
  )
}
