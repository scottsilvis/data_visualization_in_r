# paired_analysis.R
# Purpose: Paired t-test and Wilcoxon signed-rank test for two visits in one group.
# Input: The visits-style CSV path and one named analysis list from 00_run.R.
# Output: Tables, plot, caption text, and methods prose in the run_analysis() format.

# ---- Prepare paired data (shared) ----

# path: one CSV path string, long layout with one row per subject and visit.
# spec: analysis list with id, outcome, group, time (exact CSV headers),
#   group_level (one group label), and visits (two visit labels; the
#   first visit is listed first in comparisons).
# numeric_outcome: TRUE for numeric outcomes (adds a first minus second
#   difference); FALSE keeps outcomes as text labels for binary analyses.
# Returns a list with:
#   pairs: data frame, one row per complete pair (id, first, second, and
#     difference when the outcome is numeric)
#   pairing: one-row data frame of eligible, analyzed, excluded, and missing counts
#   excluded: data frame of excluded subjects (id, reason); zero rows if none
prepare_paired_data <- function(path, spec, numeric_outcome = TRUE) {
  columns <- c(spec$id, spec$outcome, spec$group, spec$time)
  if (length(columns) != 4L || anyDuplicated(columns)) {
    stop("Set distinct ID, outcome, group, and time columns for paired analyses.")
  }
  visits <- spec$visits
  if (!is.character(visits) || length(visits) != 2L || anyDuplicated(visits) || anyNA(visits)) {
    stop("Set visits to two distinct visit labels; the first minus the second is the difference.")
  }
  if (length(spec$group_level) != 1L || !is.character(spec$group_level)) {
    stop("Set group_level to one group label.")
  }
  raw <- readr::read_csv(
    path, col_types = readr::cols(.default = readr::col_character()), progress = FALSE
  )
  if (nrow(readr::problems(raw))) stop("CSV has parsing problems.")
  if (!all(columns %in% names(raw))) {
    stop("Missing columns: ", paste(setdiff(columns, names(raw)), collapse = ", "))
  }
  data <- as.data.frame(raw[columns])
  names(data) <- c("id", "value", "group", "time")
  if (anyNA(data[c("id", "group", "time")])) stop("ID, group, and visit values must be present.")
  if (anyDuplicated(data[c("id", "time")])) stop("Repeated observation keys: id + time")
  if (anyDuplicated(unique(data[c("id", "group")])$id)) {
    stop("Each subject must belong to a single group.")
  }
  if (!spec$group_level %in% data$group) stop("Group not found in the data: ", spec$group_level)
  if (!all(visits %in% data$time)) {
    stop("Visits not found in the data: ", paste(setdiff(visits, data$time), collapse = ", "))
  }

  # Eligible subjects belong to the selected group, whether or not they have visit rows.
  eligible_ids <- unique(data$id[data$group == spec$group_level])
  selected <- data[data$group == spec$group_level & data$time %in% visits, , drop = FALSE]
  if (numeric_outcome) {
    selected$value <- parse_numeric(selected$value, "Outcome")
  }

  # Match IDs within each visit. The match index also distinguishes absent rows
  # from present rows with missing measurements.
  first_visit <- selected[selected$time == visits[1], , drop = FALSE]
  second_visit <- selected[selected$time == visits[2], , drop = FALSE]
  first_index <- match(eligible_ids, first_visit$id)
  second_index <- match(eligible_ids, second_visit$id)
  first <- first_visit$value[first_index]
  second <- second_visit$value[second_index]
  row_first <- !is.na(first_index)
  row_second <- !is.na(second_index)
  complete <- !is.na(first) & !is.na(second)

  excluded_ids <- eligible_ids[!complete]
  reason <- ifelse(!row_first[!complete] | !row_second[!complete],
                   "missing visit row", "missing outcome")
  excluded <- data.frame(id = excluded_ids, reason = reason)
  pairs <- data.frame(id = eligible_ids[complete], first = first[complete],
                      second = second[complete])
  if (numeric_outcome) pairs$difference <- pairs$first - pairs$second
  if (nrow(pairs) < 2L) stop("At least two complete pairs are required.")

  pairing <- data.frame(
    group = spec$group_level, visit_1 = visits[1], visit_2 = visits[2],
    eligible_subjects = length(eligible_ids), analyzed_pairs = nrow(pairs),
    excluded_subjects = length(excluded_ids),
    missing_rows_visit_1 = sum(!row_first), missing_rows_visit_2 = sum(!row_second),
    missing_outcomes_visit_1 = sum(row_first & is.na(first)),
    missing_outcomes_visit_2 = sum(row_second & is.na(second))
  )
  list(pairs = pairs, pairing = pairing, excluded = excluded)
}

# pairing: one-row data frame from prepare_paired_data(). difference: TRUE to
# state the first minus second difference. Returns methods sentences.
pairing_sentence <- function(pairing, difference = TRUE) {
  matching <- sprintf("Pairs were matched by subject ID within group %s (%s and %s).",
                      pairing$group, pairing$visit_1, pairing$visit_2)
  if (difference) {
    matching <- sprintf("Pairs were matched by subject ID within group %s, and the difference was %s minus %s.",
                        pairing$group, pairing$visit_1, pairing$visit_2)
  }
  paste(matching, sprintf(paste(
    "Of %d eligible subjects, %d complete pairs were analyzed and %d were excluded.",
    "Missing visit rows: %d for %s, %d for %s.",
    "Missing outcomes in present rows: %d for %s, %d for %s."
  ),
  pairing$eligible_subjects, pairing$analyzed_pairs, pairing$excluded_subjects,
  pairing$missing_rows_visit_1, pairing$visit_1, pairing$missing_rows_visit_2, pairing$visit_2,
  pairing$missing_outcomes_visit_1, pairing$visit_1, pairing$missing_outcomes_visit_2, pairing$visit_2))
}

# excluded: data frame (id, reason) from prepare_paired_data().
# Returns one methods sentence, or NULL when no subject was excluded.
excluded_pairs_sentence <- function(excluded) {
  if (!nrow(excluded)) return(NULL)
  paste0("Excluded subjects: ", paste(
    sprintf("%s (%s)", excluded$id, excluded$reason), collapse = "; "), ".")
}

# alternative: one valid alternative string; first, second: visit labels.
# Returns the alternative hypothesis in words for the methods text.
alternative_sentence <- function(alternative, first, second) {
  switch(alternative,
    two.sided = sprintf("the paired differences (%s minus %s) are not centered at zero", first, second),
    greater = sprintf("%s values tend to be greater than %s values", first, second),
    less = sprintf("%s values tend to be less than %s values", first, second))
}

# ---- Run a paired analysis ----

# path: one CSV path string. spec: one named analysis list.
# Returns tables, plot, annotation, diagnostic (NULL), and methods in the
# same shape as run_analysis() for the other methods.
run_paired <- function(path, spec) {
  alternative <- check_alternative(spec)
  annotate <- check_annotate(spec)
  fit <- switch(spec$method,
    paired_t_test = fit_paired_t,
    wilcoxon_signed_rank = fit_signed_rank,
    stop("Unknown method: ", spec$method)
  )
  input <- prepare_paired_data(path, spec)
  test <- fit(input$pairs, spec, alternative)
  visits <- spec$visits

  long <- data.frame(
    id = rep(input$pairs$id, 2L),
    visit = factor(rep(visits, each = nrow(input$pairs)), levels = visits),
    value = c(input$pairs$first, input$pairs$second)
  )
  plot <- ggplot2::ggplot(long, ggplot2::aes(visit, value, group = id)) +
    ggplot2::geom_line(alpha = 0.4) + ggplot2::geom_point() +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(
      y = spec$outcome, x = NULL,
      caption = if (annotate) test$annotation
    ) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))

  list(
    tables = list(pairing = input$pairing, excluded_subjects = input$excluded,
                  differences = input$pairs, comparisons = test$comparisons),
    plot = plot, annotation = if (annotate) test$annotation, diagnostic = NULL,
    methods = paste(
      sprintf("%s was compared between %s and %s in group %s.", spec$outcome, visits[1],
              visits[2], spec$group_level),
      pairing_sentence(input$pairing), excluded_pairs_sentence(input$excluded), test$methods,
      sprintf("The alternative hypothesis was that %s (%s).",
              alternative_sentence(alternative, visits[1], visits[2]), alternative),
      spec$notes
    )
  )
}

# ---- Paired t-test ----

# pairs: data frame of complete pairs with numeric first, second, difference.
# spec supplies confidence (proportion); alternative is a valid alternative string.
# Returns the comparison table, caption text, and methods sentence.
fit_paired_t <- function(pairs, spec, alternative) {
  confidence <- check_confidence(spec)
  if (length(unique(pairs$difference)) == 1L) {
    stop("Paired differences are constant, so the t-test cannot be computed.")
  }
  test <- stats::t.test(pairs$first, pairs$second, paired = TRUE,
                        alternative = alternative, conf.level = confidence)
  comparisons <- data.frame(
    comparison = paste(spec$visits, collapse = " - "), group = spec$group_level,
    n_pairs = nrow(pairs), mean_difference = unname(test$estimate),
    lower = test$conf.int[1], upper = test$conf.int[2], confidence = confidence,
    t_statistic = unname(test$statistic), df = unname(test$parameter),
    p_value = test$p.value, alternative = alternative
  )
  list(
    comparisons = comparisons,
    annotation = sprintf("%s (n = %d): mean difference %.3g (CI %.3g to %.3g), t(%g) = %.3g, p %s (%s)",
                         comparisons$comparison, comparisons$n_pairs, comparisons$mean_difference,
                         comparisons$lower, comparisons$upper, comparisons$df,
                         comparisons$t_statistic,
                         format.pval(comparisons$p_value, digits = 3, eps = 0.001), alternative),
    methods = sprintf(paste(
      "A paired t-test (stats::t.test with paired = TRUE) was used, with a %g%% confidence",
      "interval for the mean paired difference. It assumes the paired differences are",
      "approximately normal."
    ), confidence * 100)
  )
}

# ---- Wilcoxon signed-rank test ----

# pairs: data frame of complete pairs with numeric first, second, difference.
# alternative is a valid alternative string. spec supplies visits and group_level.
# Returns the comparison table, caption text, and methods sentence.
fit_signed_rank <- function(pairs, spec, alternative) {
  zero_count <- sum(pairs$difference == 0)
  if (zero_count == nrow(pairs)) {
    stop("Every paired difference is zero, so the signed-rank test cannot be computed.")
  }
  # exact = FALSE gives the normal approximation. R drops zero differences before
  # ranking and applies a tie correction to the variance; correct = TRUE adds the
  # continuity correction.
  test <- stats::wilcox.test(pairs$first, pairs$second, paired = TRUE,
                             alternative = alternative, exact = FALSE, correct = TRUE)
  comparisons <- data.frame(
    comparison = paste(spec$visits, collapse = " - "), group = spec$group_level,
    n_pairs = nrow(pairs), n_zero_differences = zero_count,
    n_nonzero_differences = nrow(pairs) - zero_count,
    v_statistic = unname(test$statistic), p_value = test$p.value,
    alternative = alternative, continuity_correction = TRUE, exact = FALSE
  )
  list(
    comparisons = comparisons,
    annotation = sprintf("%s (n = %d, %d zero): V = %.3g, p %s (%s)",
                         comparisons$comparison, comparisons$n_pairs, zero_count,
                         comparisons$v_statistic,
                         format.pval(comparisons$p_value, digits = 3, eps = 0.001), alternative),
    methods = paste(
      "The Wilcoxon signed-rank test (stats::wilcox.test with paired = TRUE, exact = FALSE,",
      "correct = TRUE) used the normal approximation with a continuity correction.",
      sprintf("Of %d complete pairs, %d had a zero difference.", nrow(pairs), zero_count),
      "Zero differences were dropped before ranking, so the approximation used only the",
      sprintf("%d nonzero differences; tied absolute differences received average ranks and a",
              nrow(pairs) - zero_count),
      "tie correction in the variance. V is the sum of ranks of positive differences."
    )
  )
}

# ---- Exact McNemar test ----

# path: one CSV path string, visits layout with a binary outcome label.
# spec: paired analysis settings with event, optional non_event, and annotate.
# Both outcome labels are single strings. Supply both for single-label data.
# Returns tables, plot, annotation, diagnostic (NULL), and methods.
run_mcnemar <- function(path, spec) {
  annotate <- check_annotate(spec)
  if (!is.character(spec$event) || length(spec$event) != 1L ||
      is.na(spec$event) || !nzchar(spec$event)) {
    stop("Set event to one non-empty outcome label.")
  }
  input <- prepare_paired_data(path, spec, numeric_outcome = FALSE)
  pairs <- input$pairs
  visits <- spec$visits
  labels <- unique(c(pairs$first, pairs$second))
  non_event <- spec$non_event
  if (is.null(non_event)) {
    # Existing configurations can still infer the second label when the event occurs.
    if (!spec$event %in% labels) {
      stop("Event label not found among the complete pairs. Set non_event explicitly ",
           "if the event did not occur: ", spec$event)
    }
    other_labels <- setdiff(labels, spec$event)
    if (length(other_labels) > 1L) {
      stop("The outcome must have two labels: the event and one other. Found: ",
           paste(labels, collapse = ", "))
    }
    non_event <- if (length(other_labels)) other_labels else paste("not", spec$event)
  } else {
    if (!is.character(non_event) || length(non_event) != 1L ||
        is.na(non_event) || !nzchar(non_event) || non_event == spec$event) {
      stop("Set non_event to one non-empty outcome label distinct from event.")
    }
    unknown_labels <- setdiff(labels, c(spec$event, non_event))
    if (length(unknown_labels)) {
      stop("Unexpected outcome labels among the complete pairs: ",
           paste(unknown_labels, collapse = ", "))
    }
  }

  event_first <- pairs$first == spec$event
  event_second <- pairs$second == spec$event
  both <- sum(event_first & event_second)
  first_only <- sum(event_first & !event_second)
  second_only <- sum(!event_first & event_second)
  neither <- sum(!event_first & !event_second)
  discordant <- first_only + second_only

  # Rows are the first visit; columns are the second visit.
  paired_table <- data.frame(
    first_visit = visits[1], first_outcome = c(spec$event, non_event),
    second_event = c(both, second_only), second_non_event = c(first_only, neither)
  )
  names(paired_table)[3:4] <- paste0(visits[2], ": ", c(spec$event, non_event))
  discordant_pairs <- data.frame(
    direction = c(sprintf("%s at %s only (%s at %s)", spec$event, visits[1], non_event, visits[2]),
                  sprintf("%s at %s only (%s at %s)", spec$event, visits[2], non_event, visits[1])),
    n = c(first_only, second_only)
  )
  p_value <- NA_real_
  status <- "not computed: no discordant pairs"
  if (discordant > 0L) {
    p_value <- stats::binom.test(first_only, discordant, p = 0.5, alternative = "two.sided")$p.value
    status <- "computed"
  }
  comparisons <- data.frame(
    comparison = paste(visits, collapse = " vs "), group = spec$group_level, event = spec$event,
    n_pairs = nrow(pairs), n_discordant = discordant,
    n_first_only = first_only, n_second_only = second_only,
    proportion_first_only = if (discordant > 0L) first_only / discordant else NA_real_,
    p_value = p_value, alternative = "two.sided", status = status
  )
  annotation <- NULL
  if (annotate) {
    annotation <- if (discordant > 0L) {
      sprintf("%s: %d vs %d discordant pairs (%s only at %s vs at %s), exact p %s",
              comparisons$comparison, first_only, second_only, spec$event, visits[1], visits[2],
              format_p(p_value))
    } else {
      sprintf("%s: no discordant pairs, McNemar test not computed", comparisons$comparison)
    }
  }
  tile_data <- data.frame(
    first = factor(rep(c(spec$event, non_event), 2L), levels = c(non_event, spec$event)),
    second = factor(rep(c(spec$event, non_event), each = 2L), levels = c(spec$event, non_event)),
    n = c(both, second_only, first_only, neither)
  )
  plot <- ggplot2::ggplot(tile_data, ggplot2::aes(second, first)) +
    ggplot2::geom_tile(fill = NA, color = "grey40") +
    ggplot2::geom_text(ggplot2::aes(label = n), size = 6) +
    ggplot2::labs(x = paste("Outcome at", visits[2]), y = NULL)
  plot <- finish_plot(plot, paste("Outcome at", visits[1]), annotation)

  test_sentence <- sprintf(paste(
    "The exact McNemar test was the two-sided exact binomial test (stats::binom.test, p = 0.5)",
    "of the %d discordant pairs: %d with %s at %s only and %d with %s at %s only."
  ), discordant, first_only, spec$event, visits[1], second_only, spec$event, visits[2])
  if (discordant == 0L) {
    test_sentence <- "There were no discordant pairs, so the exact McNemar test could not be computed."
  }
  list(
    tables = list(pairing = input$pairing, excluded_subjects = input$excluded,
                  paired_table = paired_table, discordant_pairs = discordant_pairs,
                  comparisons = comparisons),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf("The binary outcome %s (event = %s, non-event = %s) was compared between %s and %s in group %s.",
              spec$outcome, spec$event, non_event, visits[1], visits[2], spec$group_level),
      pairing_sentence(input$pairing, difference = FALSE),
      excluded_pairs_sentence(input$excluded), test_sentence, spec$notes
    )
  )
}
