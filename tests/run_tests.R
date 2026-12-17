# run_tests.R
# Purpose: Check both model workflows and verify the outputs from the study runner.
# Run from the study repository root: Rscript tests/run_tests.R
# Uses committed synthetic CSVs and writes integration outputs in temporary folders.

# ---- Check analysis outputs ----
source("00_run.R")
source("r/study_analysis.R")
source("r/ridge_analysis.R")
source("r/classification_compare.R")
source("r/common_helpers.R")
source("r/independent_analysis.R")
source("r/paired_analysis.R")
source("r/correlation_analysis.R")
source("r/regression_analysis.R")
source("r/categorical_analysis.R")
source("r/run_study.R")

endpoint <- study$analyses$endpoint
endpoint_result <- run_analysis(study$datasets$endpoint, endpoint)
stopifnot(
  nrow(endpoint_result$tables$comparisons) == choose(length(endpoint$group_levels), 2),
  all(endpoint_result$tables$comparisons$adjustment == "tukey"),
  grepl(endpoint$annotate, endpoint_result$annotation, fixed = TRUE)
)
endpoint$annotate <- "Low - Control"
new_endpoint <- run_analysis(study$datasets$endpoint, endpoint)
stopifnot(
  identical(endpoint_result$tables$comparisons, new_endpoint$tables$comparisons),
  grepl(endpoint$annotate, new_endpoint$annotation, fixed = TRUE)
)

kruskal <- study$analyses$endpoint_kruskal
kruskal_result <- run_analysis(study$datasets$endpoint, kruskal)
endpoint_values <- read.csv(study$datasets$endpoint)
endpoint_values$treatment <- factor(endpoint_values$treatment, levels = kruskal$group_levels)
reference_test <- kruskal.test(value ~ treatment, data = endpoint_values)
pairs <- kruskal_result$tables$comparisons
stopifnot(
  nrow(pairs) == choose(length(kruskal$group_levels), 2),
  all(pairs$adjustment == "holm"),
  isTRUE(all.equal(pairs$p_adjusted, p.adjust(pairs$p_value, "holm"))),
  isTRUE(all.equal(kruskal_result$tables$omnibus$statistic, unname(reference_test$statistic))),
  kruskal_result$tables$omnibus$df == length(kruskal$group_levels) - 1L,
  isTRUE(all.equal(kruskal_result$tables$omnibus$p_value, reference_test$p.value)),
  grepl("holm", kruskal_result$methods, fixed = TRUE),
  grepl("all pairwise", kruskal_result$methods, fixed = TRUE),
  grepl(kruskal$annotate, kruskal_result$annotation, fixed = TRUE)
)
# Changing the annotation must not change any table.
kruskal$annotate <- "Low - Control"
new_kruskal <- run_analysis(study$datasets$endpoint, kruskal)
kruskal$annotate <- NULL
no_annotation <- run_analysis(study$datasets$endpoint, kruskal)
stopifnot(
  identical(kruskal_result$tables, new_kruskal$tables),
  identical(kruskal_result$tables, no_annotation$tables),
  grepl("Low - Control", new_kruskal$annotation, fixed = TRUE),
  is.null(no_annotation$annotation)
)

# ---- Check Wilcoxon rank-sum against wilcox.test() ----

# Fixture with ties, a missing outcome, and a third group that must be excluded.
rank_fixture <- tempfile(fileext = ".csv")
rank_rows <- data.frame(
  subject_id = sprintf("s%02d", 1:21),
  treatment = rep(c("Control", "High", "Low"), each = 7),
  value = c(1, 2, 2, 3, 5, 5, NA,  2, 4, 5, 5, 6, 8, 9,  7, 7, 7, 8, 8, 9, 9)
)
write.csv(rank_rows, rank_fixture, row.names = FALSE, na = "")
wilcoxon <- study$analyses$endpoint_wilcoxon
high <- c(2, 4, 5, 5, 6, 8, 9)
control <- c(1, 2, 2, 3, 5, 5)
direct <- suppressWarnings(wilcox.test(high, control, alternative = "greater", exact = FALSE, correct = TRUE))
wilcoxon$alternative <- "greater"
rank_result <- run_analysis(rank_fixture, wilcoxon)
rank_row <- rank_result$tables$comparisons
stopifnot(
  rank_row$comparison == "High - Control",
  rank_row$n_group_1 == 7L, rank_row$n_group_2 == 6L,
  isTRUE(all.equal(rank_row$w_statistic, unname(direct$statistic))),
  isTRUE(all.equal(rank_row$p_value, direct$p.value)),
  rank_row$alternative == "greater",
  grepl("continuity correction was applied", rank_result$methods, fixed = TRUE),
  grepl("Low (7 input rows, 7 observed)", rank_result$methods, fixed = TRUE),
  grepl("1 input rows had missing outcomes", rank_result$methods, fixed = TRUE),
  identical(rank_result$tables$excluded_groups$group, "Low"),
  identical(sum(rank_result$tables$observations$n), rank_row$n_group_1 + rank_row$n_group_2)
)
# Reversing the group order reverses the one-sided direction.
wilcoxon$groups <- rev(wilcoxon$groups)
reversed_rank <- run_analysis(rank_fixture, wilcoxon)$tables$comparisons
reversed_direct <- suppressWarnings(wilcox.test(control, high, alternative = "greater", exact = FALSE, correct = TRUE))
stopifnot(
  reversed_rank$comparison == "Control - High",
  isTRUE(all.equal(reversed_rank$p_value, reversed_direct$p.value)),
  isTRUE(all.equal(reversed_rank$w_statistic + rank_row$w_statistic, 7 * 6)),
  !isTRUE(all.equal(reversed_rank$p_value, rank_row$p_value))
)
# The annotation setting changes only the figure caption.
wilcoxon$groups <- rev(wilcoxon$groups)
wilcoxon$annotate <- FALSE
quiet_rank <- run_analysis(rank_fixture, wilcoxon)
stopifnot(identical(quiet_rank$tables, rank_result$tables), is.null(quiet_rank$annotation))
unlink(rank_fixture)

# ---- Check paired t-test and signed-rank against base R ----

# Fixture: High subjects h01-h10 are complete (with ties and zero differences),
# h11 lacks a Week 8 row, h12 has a blank Baseline. Low rows must be ignored.
# Rows are shuffled to confirm matching uses subject ID, not position.
baseline <- c(10, 12, 11, 13, 15, 14, 10, 16, 12, 11)
change <- c(2, 2, 0, 0, -1, 1, 3, -3, 2, 4)
week8 <- baseline + change
paired_rows <- rbind(
  data.frame(subject_id = sprintf("h%02d", 1:10), treatment = "High", visit = "Baseline", value = baseline),
  data.frame(subject_id = sprintf("h%02d", 1:10), treatment = "High", visit = "Week 8", value = week8),
  data.frame(subject_id = c("h11", "h12"), treatment = "High", visit = "Baseline", value = c(9, NA)),
  data.frame(subject_id = "h12", treatment = "High", visit = "Week 8", value = 20),
  data.frame(subject_id = c("l01", "l02"), treatment = "Low", visit = "Baseline", value = c(1, 50))
)
set.seed(4817)
paired_rows <- paired_rows[sample(nrow(paired_rows)), ]
paired_fixture <- tempfile(fileext = ".csv")
write.csv(paired_rows, paired_fixture, row.names = FALSE, na = "")

paired_t <- study$analyses$visits_paired_t
paired_t$alternative <- "greater"
t_result <- run_analysis(paired_fixture, paired_t)
t_row <- t_result$tables$comparisons
direct_t <- t.test(week8, baseline, paired = TRUE, alternative = "greater", conf.level = 0.95)
pairing <- t_result$tables$pairing
stopifnot(
  t_row$comparison == "Week 8 - Baseline", t_row$n_pairs == 10L,
  isTRUE(all.equal(t_row$mean_difference, unname(direct_t$estimate))),
  isTRUE(all.equal(c(t_row$lower, t_row$upper), as.numeric(direct_t$conf.int))),
  isTRUE(all.equal(t_row$t_statistic, unname(direct_t$statistic))),
  t_row$df == 9, isTRUE(all.equal(t_row$p_value, direct_t$p.value)),
  pairing$eligible_subjects == 12L, pairing$analyzed_pairs == 10L, pairing$excluded_subjects == 2L,
  # visit_1 is Week 8 (h11 has no row); visit_2 is Baseline (h12 is blank).
  pairing$missing_rows_visit_1 == 1L, pairing$missing_rows_visit_2 == 0L,
  pairing$missing_outcomes_visit_1 == 0L, pairing$missing_outcomes_visit_2 == 1L,
  identical(sort(t_result$tables$excluded_subjects$id), c("h11", "h12")),
  identical(sort(t_result$tables$excluded_subjects$reason), c("missing outcome", "missing visit row")),
  grepl("10 complete pairs were analyzed and 2 were excluded", t_result$methods, fixed = TRUE)
)
# Reversing the visits flips the sign and the one-sided direction.
paired_t$visits <- rev(paired_t$visits)
reversed_t <- run_analysis(paired_fixture, paired_t)$tables$comparisons
stopifnot(
  isTRUE(all.equal(reversed_t$mean_difference, -t_row$mean_difference)),
  isTRUE(all.equal(reversed_t$p_value, t.test(baseline, week8, paired = TRUE, alternative = "greater")$p.value)),
  isTRUE(all.equal(reversed_t$p_value, t.test(week8, baseline, paired = TRUE, alternative = "less")$p.value)),
  !isTRUE(all.equal(reversed_t$p_value, t_row$p_value))
)
paired_t$visits <- rev(paired_t$visits)
paired_t$annotate <- FALSE
quiet_t <- run_analysis(paired_fixture, paired_t)
stopifnot(identical(quiet_t$tables, t_result$tables), is.null(quiet_t$annotation))

signed_rank <- study$analyses$visits_signed_rank
signed_rank$group_level <- "High"
signed_rank$alternative <- "greater"
sr_result <- run_analysis(paired_fixture, signed_rank)
sr_row <- sr_result$tables$comparisons
direct_sr <- suppressWarnings(wilcox.test(week8, baseline, paired = TRUE, alternative = "greater",
                                          exact = FALSE, correct = TRUE))
stopifnot(
  sr_row$n_pairs == 10L, sr_row$n_zero_differences == 2L, sr_row$n_nonzero_differences == 8L,
  isTRUE(all.equal(sr_row$v_statistic, unname(direct_sr$statistic))),
  isTRUE(all.equal(sr_row$p_value, direct_sr$p.value)),
  grepl("Zero differences were dropped", sr_result$methods, fixed = TRUE)
)
signed_rank$visits <- rev(signed_rank$visits)
reversed_sr <- run_analysis(paired_fixture, signed_rank)$tables$comparisons
direct_reversed_sr <- suppressWarnings(wilcox.test(baseline, week8, paired = TRUE, alternative = "greater",
                                                   exact = FALSE, correct = TRUE))
stopifnot(
  isTRUE(all.equal(reversed_sr$p_value, direct_reversed_sr$p.value)),
  isTRUE(all.equal(reversed_sr$v_statistic + sr_row$v_statistic, 8 * 9 / 2)),
  !isTRUE(all.equal(reversed_sr$p_value, sr_row$p_value))
)

# Duplicate keys, all-zero differences, and constant differences are errors.
duplicate_rows <- rbind(paired_rows, paired_rows[1, ])
duplicate_fixture <- tempfile(fileext = ".csv")
write.csv(duplicate_rows, duplicate_fixture, row.names = FALSE, na = "")
for (spec in list(paired_t, signed_rank)) {
  message_text <- tryCatch(run_analysis(duplicate_fixture, spec), error = conditionMessage)
  stopifnot(is.character(message_text), grepl("Repeated observation keys", message_text, fixed = TRUE))
}
zero_rows <- paired_rows
zero_rows$value[zero_rows$treatment == "High" & zero_rows$visit == "Week 8"] <-
  zero_rows$value[match(paste(zero_rows$subject_id[zero_rows$visit == "Week 8" & zero_rows$treatment == "High"], "Baseline"),
                        paste(zero_rows$subject_id, zero_rows$visit))]
zero_fixture <- tempfile(fileext = ".csv")
write.csv(zero_rows, zero_fixture, row.names = FALSE, na = "")
zero_message <- tryCatch(run_analysis(zero_fixture, signed_rank), error = conditionMessage)
stopifnot(is.character(zero_message), grepl("Every paired difference is zero", zero_message, fixed = TRUE))
constant_message <- tryCatch(run_analysis(zero_fixture, paired_t), error = conditionMessage)
stopifnot(is.character(constant_message), grepl("constant", constant_message, fixed = TRUE))
# IDs and visits can contain spaces without changing which rows are paired.
collision_fixture <- tempfile(fileext = ".csv")
write.csv(data.frame(
  subject_id = c("A", "A", "A Week", "A Week", "B", "B Week"),
  treatment = "High",
  visit = c("Week 8", "8", "Week 8", "8", "Week 8", "Week 8"),
  value = c(10, 3, 20, 4, 25, 15)
), collision_fixture, row.names = FALSE)
colliding_labels <- study$analyses$visits_paired_t
colliding_labels$visits <- c("Week 8", "8")
collision_result <- run_analysis(collision_fixture, colliding_labels)$tables
stopifnot(
  identical(collision_result$differences$id, c("A", "A Week")),
  identical(collision_result$differences$difference, c(7, 16)),
  collision_result$pairing$missing_rows_visit_2 == 2L
)

# Variable differences remain valid at small measurement scales.
small_pairs <- data.frame(first = c(1e-18, 2e-18, 4e-18), second = c(0, 0, 0))
small_pairs$difference <- small_pairs$first - small_pairs$second
small_result <- fit_paired_t(small_pairs, study$analyses$visits_paired_t, "two.sided")
small_reference <- t.test(small_pairs$first, small_pairs$second, paired = TRUE)
stopifnot(isTRUE(all.equal(small_result$comparisons$t_statistic,
                          unname(small_reference$statistic))))

unlink(c(paired_fixture, duplicate_fixture, zero_fixture, collision_fixture))

# ---- Check Welch t-test and Welch ANOVA ----

# data: data frame to write. Returns the path of a temporary CSV.
write_fixture <- function(data) {
  path <- tempfile(fileext = ".csv")
  write.csv(data, path, row.names = FALSE, na = "")
  path
}
control_values <- c(10, 12, 12, 13, 15, 15, 18)
high_values <- c(14, 16, 16, 19, 21, 21, 25, 30)
welch_fixture <- write_fixture(data.frame(
  subject_id = sprintf("w%02d", 1:18),
  treatment = rep(c("Control", "High", "Low"), c(7, 8, 3)),
  value = c(control_values, high_values, 1, 2, 3)
))
welch <- study$analyses$endpoint_welch
welch$alternative <- "greater"
welch$confidence <- 0.9
welch_result <- run_analysis(welch_fixture, welch)
welch_row <- welch_result$tables$comparisons
direct_welch <- t.test(high_values, control_values, var.equal = FALSE,
                       alternative = "greater", conf.level = 0.9)
stopifnot(
  welch_row$comparison == "High - Control",
  welch_row$n_group_1 == 8L, welch_row$n_group_2 == 7L,
  isTRUE(all.equal(welch_row$mean_difference, mean(high_values) - mean(control_values))),
  isTRUE(all.equal(c(welch_row$lower, welch_row$upper), as.numeric(direct_welch$conf.int))),
  isTRUE(all.equal(welch_row$t_statistic, unname(direct_welch$statistic))),
  isTRUE(all.equal(welch_row$df, unname(direct_welch$parameter))),
  welch_row$df != 13,
  isTRUE(all.equal(welch_row$p_value, direct_welch$p.value)),
  isTRUE(all.equal(welch_result$tables$group_summaries$sd, c(sd(high_values), sd(control_values)))),
  identical(welch_result$tables$excluded_groups$group, "Low"),
  grepl("Low (3 input rows, 3 observed)", welch_result$methods, fixed = TRUE),
  grepl("var.equal = FALSE", welch_result$methods, fixed = TRUE)
)
welch$groups <- rev(welch$groups)
reversed_welch <- run_analysis(welch_fixture, welch)$tables$comparisons
stopifnot(
  reversed_welch$comparison == "Control - High",
  isTRUE(all.equal(reversed_welch$mean_difference, -welch_row$mean_difference)),
  isTRUE(all.equal(reversed_welch$t_statistic, -welch_row$t_statistic)),
  isTRUE(all.equal(reversed_welch$p_value,
                   t.test(control_values, high_values, alternative = "greater", conf.level = 0.9)$p.value)),
  isTRUE(all.equal(reversed_welch$p_value,
                   t.test(high_values, control_values, alternative = "less")$p.value)),
  !isTRUE(all.equal(reversed_welch$p_value, welch_row$p_value))
)

anova_spec <- study$analyses$endpoint_welch_anova
anova_result <- run_analysis(study$datasets$endpoint, anova_spec)
direct_anova <- oneway.test(value ~ treatment, data = endpoint_values, var.equal = FALSE)
omnibus <- anova_result$tables$omnibus
stopifnot(
  isTRUE(all.equal(omnibus$f_statistic, unname(direct_anova$statistic))),
  omnibus$df_numerator == 2,
  isTRUE(all.equal(omnibus$df_denominator, unname(direct_anova$parameter[2]))),
  isTRUE(all.equal(omnibus$p_value, direct_anova$p.value)),
  !"comparisons" %in% names(anova_result$tables),
  grepl("omnibus test only", anova_result$methods, fixed = TRUE)
)
two_group_fixture <- write_fixture(subset(endpoint_values, treatment != "Low"))
anova_spec$group_levels <- c("Control", "High")
two_group_message <- tryCatch(run_analysis(two_group_fixture, anova_spec), error = conditionMessage)
stopifnot(is.character(two_group_message), grepl("three or more groups", two_group_message, fixed = TRUE))
constant_group <- endpoint_values
constant_group$value[constant_group$treatment == "Control"] <- 1
constant_group_fixture <- write_fixture(constant_group)
variance_error <- tryCatch(
  run_analysis(constant_group_fixture, study$analyses$endpoint_welch_anova),
  error = conditionMessage
)
stopifnot(is.character(variance_error), grepl("positive variance", variance_error, fixed = TRUE))
unlink(c(welch_fixture, two_group_fixture, constant_group_fixture))

# ---- Check Fisher exact test ----

fisher_rows <- data.frame(
  subject_id = sprintf("f%02d", 1:24),
  treatment = rep(c("High", "Control", "Low"), c(7, 7, 10)),
  response = c(rep("No", 6), NA, rep("Yes", 4), rep("No", 3), rep("Yes", 5), rep("No", 5))
)
fisher_fixture <- write_fixture(fisher_rows)
fisher <- study$analyses$responders_fisher
fisher$alternative <- "less"
fisher_result <- run_analysis(fisher_fixture, fisher)
fisher_row <- fisher_result$tables$comparisons
# Rows are High then Control; columns are Yes then No. High has a zero event cell.
expected_table <- matrix(c(0, 4, 6, 3), nrow = 2)
direct_fisher <- fisher.test(expected_table, alternative = "less", conf.int = TRUE)
counts <- fisher_result$tables$contingency_table
stopifnot(
  identical(counts$event_count, c(0L, 4L)), identical(counts$non_event_count, c(6L, 3L)),
  isTRUE(all.equal(counts$event_proportion, c(0, 4 / 7))),
  fisher_row$odds_ratio == 0, is.finite(fisher_row$upper),
  isTRUE(all.equal(fisher_row$upper, direct_fisher$conf.int[2])),
  isTRUE(all.equal(fisher_row$p_value, direct_fisher$p.value)),
  grepl("odds of Yes in High / odds of Yes in Control", fisher_row$odds_ratio_direction, fixed = TRUE),
  identical(fisher_result$tables$group_accounting$missing_outcomes, c(1L, 0L)),
  identical(fisher_result$tables$excluded_groups$group, "Low"),
  grepl("1 rows with missing outcomes", fisher_result$methods, fixed = TRUE),
  grepl("conditional", fisher_result$methods, fixed = TRUE)
)
# Reversing the groups inverts the odds ratio, which is infinite with a zero cell.
fisher$groups <- rev(fisher$groups)
fisher$alternative <- "two.sided"
fisher_reversed <- run_analysis(fisher_fixture, fisher)$tables$comparisons
stopifnot(is.infinite(fisher_reversed$odds_ratio), fisher_reversed$odds_ratio > 0,
          fisher_reversed$lower > 0, is.infinite(fisher_reversed$upper),
          isTRUE(all.equal(fisher_reversed$lower, fisher.test(matrix(c(4, 0, 3, 6), 2))$conf.int[1])))
no_events <- fisher_rows
no_events$response[!is.na(no_events$response)] <- "No"
no_event_fixture <- write_fixture(no_events)
margin_message <- tryCatch(run_analysis(no_event_fixture, fisher), error = conditionMessage)
stopifnot(is.character(margin_message), grepl("empty margin", margin_message, fixed = TRUE))
unlink(c(fisher_fixture, no_event_fixture))

# ---- Check exact McNemar test ----

# Complete pairs h01-h10 (first = Week 8, second = Baseline): both Yes h01-h03,
# Week 8 only h04-h08, Baseline only h09, neither h10. h11 has no Week 8 row and
# h12 has a blank Baseline. Low rows are ignored. Rows are shuffled.
mcnemar_rows <- function(week8_yes, baseline_yes) {
  label <- function(flag) ifelse(flag, "Yes", "No")
  rows <- rbind(
    data.frame(subject_id = sprintf("h%02d", 1:10), treatment = "High", visit = "Baseline",
               response = label(baseline_yes)),
    data.frame(subject_id = sprintf("h%02d", 1:10), treatment = "High", visit = "Week 8",
               response = label(week8_yes)),
    data.frame(subject_id = c("h11", "h12"), treatment = "High", visit = "Baseline",
               response = c("Yes", NA)),
    data.frame(subject_id = "h12", treatment = "High", visit = "Week 8", response = "Yes"),
    data.frame(subject_id = "l01", treatment = "Low", visit = "Baseline", response = "Yes")
  )
  set.seed(2954)
  rows[sample(nrow(rows)), ]
}
week8_yes <- c(TRUE, TRUE, TRUE, rep(TRUE, 5), FALSE, FALSE)
baseline_yes <- c(TRUE, TRUE, TRUE, rep(FALSE, 5), TRUE, FALSE)
mcnemar_fixture <- write_fixture(mcnemar_rows(week8_yes, baseline_yes))
mcnemar <- study$analyses$paired_binary_mcnemar
mcnemar_result <- run_analysis(mcnemar_fixture, mcnemar)
mcnemar_row <- mcnemar_result$tables$comparisons
pairing <- mcnemar_result$tables$pairing
stopifnot(
  mcnemar_row$n_pairs == 10L, mcnemar_row$n_discordant == 6L,
  mcnemar_row$n_first_only == 5L, mcnemar_row$n_second_only == 1L,
  isTRUE(all.equal(mcnemar_row$p_value, binom.test(5, 6, p = 0.5, alternative = "two.sided")$p.value)),
  identical(mcnemar_result$tables$discordant_pairs$n, c(5L, 1L)),
  grepl("Yes at Week 8 only", mcnemar_result$tables$discordant_pairs$direction[1], fixed = TRUE),
  identical(unname(unlist(mcnemar_result$tables$paired_table[1, 3:4])), c(3L, 5L)),
  identical(unname(unlist(mcnemar_result$tables$paired_table[2, 3:4])), c(1L, 1L)),
  pairing$eligible_subjects == 12L, pairing$analyzed_pairs == 10L, pairing$excluded_subjects == 2L,
  pairing$missing_rows_visit_1 == 1L, pairing$missing_outcomes_visit_2 == 1L,
  identical(sort(mcnemar_result$tables$excluded_subjects$id), c("h11", "h12")),
  grepl("10 complete pairs were analyzed and 2 were excluded", mcnemar_result$methods, fixed = TRUE)
)
# Reversing the visits swaps the discordant directions and keeps the p-value.
mcnemar$visits <- rev(mcnemar$visits)
reversed_mcnemar <- run_analysis(mcnemar_fixture, mcnemar)$tables$comparisons
stopifnot(reversed_mcnemar$n_first_only == 1L, reversed_mcnemar$n_second_only == 5L,
          isTRUE(all.equal(reversed_mcnemar$p_value, mcnemar_row$p_value)))
# No discordant pairs: the test is not computed, and the counts remain.
mcnemar$visits <- rev(mcnemar$visits)
concordant_fixture <- write_fixture(mcnemar_rows(baseline_yes, baseline_yes))
concordant_result <- run_analysis(concordant_fixture, mcnemar)
concordant_row <- concordant_result$tables$comparisons
stopifnot(
  concordant_row$n_discordant == 0L, is.na(concordant_row$p_value),
  grepl("not computed", concordant_row$status, fixed = TRUE),
  grepl("could not be computed", concordant_result$methods, fixed = TRUE),
  grepl("not computed", concordant_result$annotation, fixed = TRUE),
  concordant_result$tables$pairing$analyzed_pairs == 10L
)

# A declared non-event label permits a valid study with no observed events.
no_events_fixture <- write_fixture(mcnemar_rows(rep(FALSE, 10), rep(FALSE, 10)))
no_events_result <- run_analysis(no_events_fixture, mcnemar)
no_events_row <- no_events_result$tables$comparisons
stopifnot(
  no_events_row$n_discordant == 0L, is.na(no_events_row$p_value),
  grepl("not computed", no_events_row$status, fixed = TRUE),
  identical(unname(unlist(no_events_result$tables$paired_table[2, 3:4])), c(0L, 10L))
)
wrong_label <- mcnemar
wrong_label$non_event <- "Unknown"
label_error <- tryCatch(run_analysis(no_events_fixture, wrong_label), error = conditionMessage)
stopifnot(is.character(label_error), grepl("Unexpected outcome labels", label_error, fixed = TRUE))
unlink(no_events_fixture)

unlink(c(mcnemar_fixture, concordant_fixture))

# ---- Check Spearman correlation ----

x_values <- c(1, 2, 2, 3, 4, 4, 5, 6, 7, 7, 8, 9)
y_values <- c(2, 1, 3, 3, 5, 4, 4, 8, 6, 9, 9, 7)
spearman_fixture <- write_fixture(data.frame(
  subject_id = sprintf("s%02d", 1:14),
  measurement_a = c(x_values, 3, NA), measurement_b = c(y_values, NA, 4)
))
spearman <- study$analyses$measurements_spearman
spearman$bootstrap_replicates <- 500L
spearman_result <- run_analysis(spearman_fixture, spearman)
spearman_row <- spearman_result$tables$correlation
direct_spearman <- cor.test(x_values, y_values, method = "spearman", exact = FALSE)
subject_counts <- spearman_result$tables$subjects
stopifnot(
  spearman_row$n_complete == 12L,
  isTRUE(all.equal(spearman_row$rho, unname(direct_spearman$estimate))),
  isTRUE(all.equal(spearman_row$p_value, direct_spearman$p.value)),
  subject_counts$complete_subjects == 12L, subject_counts$excluded_subjects == 2L,
  identical(sort(spearman_result$tables$excluded_subjects$id), c("s13", "s14")),
  grepl("association", spearman_result$methods, fixed = TRUE)
)
# Reproduce the percentile bootstrap directly with the same seed and resampling.
manual_bootstrap <- function(x, y, replicates, seed) {
  set.seed(seed)
  rho <- rep(NA_real_, replicates)
  for (i in seq_len(replicates)) {
    rows <- sample.int(length(x), length(x), replace = TRUE)
    if (length(unique(x[rows])) > 1L && length(unique(y[rows])) > 1L) {
      rho[i] <- cor(x[rows], y[rows], method = "spearman")
    }
  }
  rho
}
manual_rho <- manual_bootstrap(x_values, y_values, 500L, spearman$seed)
manual_interval <- unname(quantile(manual_rho, c(0.025, 0.975), na.rm = TRUE))
stopifnot(
  isTRUE(all.equal(c(spearman_row$lower, spearman_row$upper), manual_interval)),
  spearman_row$unusable_replicates == sum(is.na(manual_rho))
)
repeat_result <- run_analysis(spearman_fixture, spearman)
stopifnot(identical(repeat_result$tables$correlation, spearman_row))
# The fixed seed must not disturb the caller's random numbers.
set.seed(3318)
invisible(run_analysis(spearman_fixture, spearman))
after_run <- runif(1)
set.seed(3318)
stopifnot(identical(after_run, runif(1)))
# Whole-row resampling with a nearly constant x gives unusable replicates, which are counted.
sparse_fixture <- write_fixture(data.frame(
  subject_id = sprintf("t%02d", 1:6), measurement_a = c(1, 1, 1, 1, 1, 2), measurement_b = 1:6
))
sparse <- spearman
sparse$bootstrap_replicates <- 200L
sparse_row <- run_analysis(sparse_fixture, sparse)$tables$correlation
sparse_manual <- manual_bootstrap(c(1, 1, 1, 1, 1, 2), 1:6, 200L, sparse$seed)
stopifnot(sparse_row$unusable_replicates > 0L,
          sparse_row$unusable_replicates == sum(is.na(sparse_manual)))
constant_fixture <- write_fixture(data.frame(
  subject_id = sprintf("c%02d", 1:5), measurement_a = 1:5, measurement_b = rep(2, 5)
))
constant_spearman <- tryCatch(run_analysis(constant_fixture, spearman), error = conditionMessage)
stopifnot(is.character(constant_spearman), grepl("constant", constant_spearman, fixed = TRUE))
unlink(c(spearman_fixture, sparse_fixture, constant_fixture))

# ---- Check linear regression against lm() ----

# Fixture: three treatment groups, numeric age, categorical sex. Row 17 lacks age and
# row 18 lacks the outcome. age2 is an exact multiple of age for the rank check.
lin_group <- rep(c("A", "B", "C"), each = 6)
lin_age <- c(30, 35, 40, 45, 50, 55, 31, 36, 41, 46, 51, 56, 29, 34, 39, 44, 49, 54)
lin_sex <- rep(c("F", "M"), 9)
lin_value <- round(10 + 2 * (lin_group == "B") + 4 * (lin_group == "C") + 0.1 * lin_age +
                     1.5 * (lin_sex == "M") + sin(1:18) * 1.2, 3)
lin_rows <- data.frame(subject_id = sprintf("r%02d", 1:18), treatment = lin_group,
                       age = lin_age, age2 = 2 * lin_age, sex = lin_sex, value = lin_value)
lin_rows$age[17] <- NA
lin_rows$age2[17] <- NA
lin_rows$value[18] <- NA
lin_fixture <- write_fixture(lin_rows)
linear <- study$analyses$regression_linear
linear$categorical_levels <- list(treatment = c("A", "B", "C"), sex = c("F", "M"))
linear_result <- run_analysis(lin_fixture, linear)
lin_complete <- lin_rows[complete.cases(lin_rows), ]
lin_complete$treatment <- factor(lin_complete$treatment, levels = c("A", "B", "C"))
lin_complete$sex <- factor(lin_complete$sex, levels = c("F", "M"))
direct_lm <- lm(value ~ treatment + age + sex, data = lin_complete)
direct_table <- summary(direct_lm)$coefficients
lin_coefficients <- linear_result$tables$coefficients
stopifnot(
  identical(lin_coefficients$term, c("(Intercept)", "treatment: B vs A", "treatment: C vs A", "age", "sex: M vs F")),
  isTRUE(all.equal(lin_coefficients$estimate, unname(direct_table[, 1]))),
  isTRUE(all.equal(lin_coefficients$std_error, unname(direct_table[, 2]))),
  isTRUE(all.equal(lin_coefficients$t_statistic, unname(direct_table[, 3]))),
  isTRUE(all.equal(lin_coefficients$p_value, unname(direct_table[, 4]))),
  isTRUE(all.equal(cbind(lin_coefficients$lower, lin_coefficients$upper), unname(confint(direct_lm)))),
  all(lin_coefficients$confidence == 0.95),
  isTRUE(all.equal(linear_result$tables$model_summary$r_squared, summary(direct_lm)$r.squared)),
  linear_result$tables$model_summary$n_input == 18L, linear_result$tables$model_summary$n_complete == 16L,
  identical(sort(linear_result$tables$excluded_subjects$id), c("r17", "r18")),
  identical(linear_result$tables$missing_values$missing, c(1L, 0L, 1L, 0L)),
  identical(linear_result$tables$model_variables$reference_level, c("A", "", "F")),
  grepl("16 of 18 subjects", linear_result$methods, fixed = TRUE)
)
# A session-wide contrast option must not override the declared reference.
previous_contrasts <- options(contrasts = c("contr.sum", "contr.poly"))
sum_session_linear <- tryCatch(run_analysis(lin_fixture, linear),
                              finally = options(previous_contrasts))
stopifnot(identical(sum_session_linear$tables$coefficients,
                    linear_result$tables$coefficients))

# Reversing the reference order changes the contrasts and leaves the fit unchanged.
linear$categorical_levels$treatment <- c("C", "B", "A")
reversed_linear <- run_analysis(lin_fixture, linear)
reversed_coefficients <- reversed_linear$tables$coefficients
reversed_lm <- lm(value ~ treatment + age + sex,
                  data = transform(lin_complete, treatment = factor(treatment, levels = c("C", "B", "A"))))
stopifnot(
  identical(reversed_coefficients$term[2:3], c("treatment: B vs C", "treatment: A vs C")),
  isTRUE(all.equal(reversed_coefficients$estimate, unname(coef(reversed_lm)))),
  isTRUE(all.equal(reversed_coefficients$estimate[2], lin_coefficients$estimate[2] - lin_coefficients$estimate[3])),
  isTRUE(all.equal(reversed_coefficients$estimate[3], -lin_coefficients$estimate[3])),
  isTRUE(all.equal(reversed_linear$tables$model_summary$r_squared, linear_result$tables$model_summary$r_squared))
)
# Rank deficiency, an unused declared level, and an undeclared categorical column.
linear$categorical_levels$treatment <- c("A", "B", "C")
linear$covariates <- c("age", "age2", "sex")
rank_message <- tryCatch(run_analysis(lin_fixture, linear), error = conditionMessage)
stopifnot(is.character(rank_message), grepl("rank-deficient", rank_message, fixed = TRUE),
          grepl("age2", rank_message, fixed = TRUE))
linear$covariates <- c("age", "sex")
linear$categorical_levels$treatment <- c("A", "B", "C", "D")
level_message <- tryCatch(run_analysis(lin_fixture, linear), error = conditionMessage)
stopifnot(is.character(level_message), grepl("no complete observations", level_message, fixed = TRUE))
linear$categorical_levels <- list(treatment = c("A", "B", "C"))
undeclared_message <- tryCatch(run_analysis(lin_fixture, linear), error = conditionMessage)
stopifnot(is.character(undeclared_message), grepl("categorical_levels", undeclared_message, fixed = TRUE))
unlink(lin_fixture)

# ---- Check logistic regression against glm() ----

log_x <- 1:30
log_z <- round(cos(1:30), 3)
log_y <- c(0, 0, 1, 0, 0, 0, 1, 0, 1, 0, 1, 0, 0, 1, 0, 1, 1, 0, 1, 1, 0, 1, 1, 1, 0, 1, 1, 1, 0, 1)
log_rows <- data.frame(subject_id = sprintf("g%02d", 1:30), response = ifelse(log_y == 1, "Yes", "No"),
                       x = log_x, z = log_z, x_twice = 2 * log_x)
log_rows$response[5] <- NA
log_rows$z[10] <- NA
log_fixture <- write_fixture(log_rows)
logistic <- study$analyses$classification_logistic
logistic$predictor <- "x"
logistic$covariates <- "z"
logistic_result <- run_analysis(log_fixture, logistic)
log_complete <- log_rows[complete.cases(log_rows), ]
log_complete$event <- as.integer(log_complete$response == "Yes")
direct_glm <- glm(event ~ x + z, family = binomial(), data = log_complete)
direct_wald <- confint.default(direct_glm, level = 0.95)
log_coefficients <- logistic_result$tables$coefficients
log_odds <- logistic_result$tables$odds_ratios
stopifnot(
  isTRUE(all.equal(log_coefficients$log_odds, unname(coef(direct_glm)))),
  isTRUE(all.equal(cbind(log_coefficients$lower, log_coefficients$upper), unname(direct_wald))),
  isTRUE(all.equal(log_coefficients$p_value, unname(summary(direct_glm)$coefficients[, 4]))),
  all(log_coefficients$interval == "Wald"), all(log_odds$interval == "Wald"),
  identical(log_odds$term, c("x", "z")),
  isTRUE(all.equal(log_odds$odds_ratio, unname(exp(coef(direct_glm))[-1]))),
  isTRUE(all.equal(cbind(log_odds$lower, log_odds$upper), unname(exp(direct_wald)[-1, ]))),
  logistic_result$tables$analysis_sample$n_complete == 28L,
  logistic_result$tables$analysis_sample$n_events == sum(log_complete$event),
  logistic_result$tables$analysis_sample$n_non_events == sum(1 - log_complete$event),
  logistic_result$tables$analysis_sample$converged,
  identical(sort(logistic_result$tables$excluded_subjects$id), c("g05", "g10")),
  grepl("Wald", logistic_result$methods, fixed = TRUE)
)
# Swapping the event and non-event labels negates the log-odds coefficients.
swapped <- logistic
swapped$event <- "No"
swapped$non_event <- "Yes"
swapped_result <- run_analysis(log_fixture, swapped)$tables$coefficients
stopifnot(isTRUE(all.equal(swapped_result$log_odds, -log_coefficients$log_odds)))
# A categorical predictor uses its first level as the reference.
cat_logistic <- logistic
cat_rows <- log_rows
cat_rows$band <- ifelse(cat_rows$x <= 10, "low", ifelse(cat_rows$x <= 20, "mid", "high"))
cat_fixture <- write_fixture(cat_rows)
cat_logistic$predictor <- "band"
cat_logistic$covariates <- "z"
cat_logistic$categorical_levels <- list(band = c("mid", "low", "high"))
cat_result <- run_analysis(cat_fixture, cat_logistic)
stopifnot(identical(cat_result$tables$odds_ratios$term[1:2], c("band: low vs mid", "band: high vs mid")))
# Separation: complete (a threshold on x) and quasi-complete (one group has only events).
separated <- write_fixture(data.frame(subject_id = sprintf("s%d", 1:8), x = 1:8,
                                      response = rep(c("No", "Yes"), each = 4)))
separation_spec <- logistic
separation_spec$predictor <- "x"
separation_spec$covariates <- NULL
complete_message <- tryCatch(run_analysis(separated, separation_spec), error = conditionMessage)
stopifnot(is.character(complete_message), grepl("separation", complete_message, fixed = TRUE))
quasi <- write_fixture(data.frame(subject_id = sprintf("q%d", 1:8), band = rep(c("A", "B"), each = 4),
                                  response = c("Yes", "Yes", "Yes", "Yes", "No", "Yes", "No", "Yes")))
separation_spec$predictor <- "band"
separation_spec$categorical_levels <- list(band = c("B", "A"))
quasi_message <- tryCatch(run_analysis(quasi, separation_spec), error = conditionMessage)
stopifnot(is.character(quasi_message), grepl("separation", quasi_message, fixed = TRUE))
stopifnot(!detect_separation(model.matrix(~ x + z, log_complete), log_complete$event))
# A large baseline relative to the spread must not hide quasi-separation.
offset_predictor <- 1 + c(0, 0, 1e-8, 2e-8)
stopifnot(detect_separation(cbind(1, offset_predictor), c(0, 1, 1, 1)))
# Rank deficiency and unknown outcome labels.
logistic$covariates <- c("z", "x_twice")
logistic_rank <- tryCatch(run_analysis(log_fixture, logistic), error = conditionMessage)
stopifnot(is.character(logistic_rank), grepl("rank-deficient", logistic_rank, fixed = TRUE),
          grepl("x_twice", logistic_rank, fixed = TRUE))
logistic$covariates <- "z"
logistic$non_event <- "Maybe"
label_message <- tryCatch(run_analysis(log_fixture, logistic), error = conditionMessage)
stopifnot(is.character(label_message), grepl("other than the event and non_event", label_message, fixed = TRUE))
unlink(c(log_fixture, cat_fixture, separated, quasi))

# ---- Check Pearson correlation ----

pearson_x <- c(1, 2, 2, 3, 4, 4, 5, 6, 7, 7, 8, 9)
pearson_y <- c(2, 1, 3, 3, 5, 4, 4, 8, 6, 9, 9, 7)
pearson_fixture <- write_fixture(data.frame(
  subject_id = sprintf("p%02d", 1:14),
  measurement_a = c(pearson_x, 3, NA), measurement_b = c(pearson_y, NA, 4)
))
pearson <- study$analyses$measurements_pearson
pearson$confidence <- 0.9
pearson_result <- run_analysis(pearson_fixture, pearson)
pearson_row <- pearson_result$tables$correlation
direct_pearson <- cor.test(pearson_x, pearson_y, method = "pearson", conf.level = 0.9)
stopifnot(
  isTRUE(all.equal(pearson_row$r, unname(direct_pearson$estimate))),
  isTRUE(all.equal(c(pearson_row$lower, pearson_row$upper), as.numeric(direct_pearson$conf.int))),
  isTRUE(all.equal(pearson_row$t_statistic, unname(direct_pearson$statistic))),
  pearson_row$df == 10, isTRUE(all.equal(pearson_row$p_value, direct_pearson$p.value)),
  pearson_result$tables$subjects$complete_subjects == 12L,
  pearson_result$tables$subjects$missing_measurement_a == 1L,
  pearson_result$tables$subjects$missing_measurement_b == 1L,
  identical(sort(pearson_result$tables$excluded_subjects$id), c("p13", "p14"))
)
constant_pearson <- write_fixture(data.frame(subject_id = sprintf("c%d", 1:6),
                                             measurement_a = 1:6, measurement_b = rep(5, 6)))
few_pearson <- write_fixture(data.frame(subject_id = c("a", "b", "c", "d"),
                                        measurement_a = c(1, 2, 3, NA), measurement_b = c(2, 1, 4, 5)))
pearson_constant_message <- tryCatch(run_analysis(constant_pearson, pearson), error = conditionMessage)
pearson_few_message <- tryCatch(run_analysis(few_pearson, pearson), error = conditionMessage)
stopifnot(grepl("constant", pearson_constant_message, fixed = TRUE),
          grepl("at least four", pearson_few_message, ignore.case = TRUE))
unlink(c(pearson_fixture, constant_pearson, few_pearson))

# ---- Check Bland-Altman agreement with hand calculations ----

# Differences (first - second) are 1, 0, -1, 1, -2: bias -0.2, SD sqrt(1.7), and
# limits -0.2 -/+ 1.96 * sqrt(1.7) = -2.755527 and 2.355527.
ba_fixture <- write_fixture(data.frame(
  subject_id = sprintf("b%d", 1:7),
  device_a = c(10, 12, 14, 16, 18, NA, 20), device_b = c(9, 12, 15, 15, 20, 5, NA)
))
agreement <- study$analyses$methods_agreement
ba_result <- run_analysis(ba_fixture, agreement)
ba_row <- ba_result$tables$agreement
stopifnot(
  ba_row$difference == "device_a - device_b", ba_row$n_complete == 5L,
  abs(ba_row$bias - (-0.2)) < 1e-12, abs(ba_row$sd_difference - sqrt(1.7)) < 1e-12,
  abs(ba_row$lower_limit - (-2.755527)) < 1e-6, abs(ba_row$upper_limit - 2.355527) < 1e-6,
  ba_result$tables$subjects$excluded_subjects == 2L,
  identical(sort(ba_result$tables$excluded_subjects$id), c("b6", "b7")),
  isTRUE(all.equal(ba_result$tables$differences$mean, c(9.5, 12, 14.5, 15.5, 19))),
  grepl("lower limit", ba_result$methods, fixed = TRUE), grepl("upper limit", ba_result$methods, fixed = TRUE),
  grepl("95% limits of agreement", ba_result$annotation, fixed = TRUE),
  identical(ba_result$plot$labels$caption, ba_result$annotation)
)
# Reversing the subtraction negates the bias and swaps and negates the limits.
agreement$first <- "device_b"
agreement$second <- "device_a"
ba_reversed <- run_analysis(ba_fixture, agreement)$tables$agreement
stopifnot(
  ba_reversed$difference == "device_b - device_a",
  isTRUE(all.equal(ba_reversed$bias, -ba_row$bias)),
  isTRUE(all.equal(ba_reversed$sd_difference, ba_row$sd_difference)),
  isTRUE(all.equal(ba_reversed$lower_limit, -ba_row$upper_limit)),
  isTRUE(all.equal(ba_reversed$upper_limit, -ba_row$lower_limit))
)
unlink(ba_fixture)

# ---- Check chi-square test of independence ----

chisq_counts <- rbind(A = c(Yes = 8, No = 4), B = c(Yes = 5, No = 7), C = c(Yes = 3, No = 9))
chisq_rows <- function(counts, missing_response = 0L) {
  rows <- do.call(rbind, lapply(rownames(counts), function(group) {
    data.frame(treatment = group,
               response = rep(c("Yes", "No"), counts[group, c("Yes", "No")]))
  }))
  rows <- cbind(subject_id = sprintf("k%02d", seq_len(nrow(rows))), rows)
  if (missing_response > 0L) rows$response[seq_len(missing_response)] <- NA
  rows
}
chisq_fixture <- write_fixture(chisq_rows(chisq_counts))
chisq_spec <- study$analyses$responders_chisq
chisq_spec$row_levels <- c("A", "B", "C")
chisq_result <- run_analysis(chisq_fixture, chisq_spec)
direct_chisq <- chisq.test(chisq_counts[, c("No", "Yes")], correct = FALSE)
chisq_cells <- chisq_result$tables$cells
cell_order <- order(match(chisq_cells$row_level, c("A", "B", "C")), chisq_cells$column_level)
stopifnot(
  isTRUE(all.equal(chisq_result$tables$test$chi_square, unname(direct_chisq$statistic))),
  chisq_result$tables$test$df == 2,
  isTRUE(all.equal(chisq_result$tables$test$p_value, direct_chisq$p.value)),
  isTRUE(all.equal(sum(chisq_cells$observed), 36)),
  isTRUE(all.equal(
    chisq_cells$standardized_residual[chisq_cells$row_level == "A" & chisq_cells$column_level == "Yes"],
    direct_chisq$stdres["A", "Yes"])),
  isTRUE(all.equal(
    chisq_cells$expected[chisq_cells$row_level == "C" & chisq_cells$column_level == "No"],
    direct_chisq$expected["C", "No"])),
  chisq_result$tables$test$cells_expected_below_5 == 0L,
  !grepl("Pearson", chisq_result$tables$test$sparse_warning, fixed = TRUE)
)
# Missing responses are excluded and counted.
missing_fixture <- write_fixture(chisq_rows(chisq_counts, missing_response = 3L))
missing_chisq <- suppressWarnings(run_analysis(missing_fixture, chisq_spec))
stopifnot(missing_chisq$tables$subjects$excluded_subjects == 3L,
          missing_chisq$tables$subjects$complete_subjects == 33L,
          sum(missing_chisq$tables$cells$observed) == 33)
# Sparse 2x2 table: the warning is raised, recorded, and points to Fisher.
sparse_counts <- rbind(A = c(Yes = 1, No = 3), B = c(Yes = 4, No = 0))
sparse_fixture <- write_fixture(chisq_rows(sparse_counts))
sparse_spec <- chisq_spec
sparse_spec$row_levels <- c("A", "B")
caught <- character()
sparse_result <- withCallingHandlers(
  run_analysis(sparse_fixture, sparse_spec),
  warning = function(w) { caught <<- c(caught, conditionMessage(w)); invokeRestart("muffleWarning") }
)
direct_sparse <- suppressWarnings(chisq.test(sparse_counts[, c("No", "Yes")], correct = FALSE))
stopifnot(
  length(caught) == 1L, grepl("expected counts below 5", caught, fixed = TRUE),
  grepl("fisher_exact", caught, fixed = TRUE),
  sparse_result$tables$test$cells_expected_below_5 == 4L,
  isTRUE(all.equal(sparse_result$tables$test$chi_square, unname(direct_sparse$statistic))),
  grepl("fisher_exact", sparse_result$methods, fixed = TRUE),
  all(sparse_result$tables$cells$expected_below_5)
)
# Empty margins and single-level variables are rejected.
empty_spec <- chisq_spec
empty_spec$column_levels <- c("No", "Yes", "Maybe")
empty_message <- tryCatch(run_analysis(chisq_fixture, empty_spec), error = conditionMessage)
one_level <- write_fixture(data.frame(subject_id = sprintf("o%d", 1:6), treatment = rep(c("A", "B"), 3),
                                      response = "Yes"))
level_spec <- chisq_spec
level_spec$row_levels <- NULL
level_spec$column_levels <- NULL
one_level_message <- tryCatch(run_analysis(one_level, level_spec), error = conditionMessage)
stopifnot(grepl("empty margin", empty_message, fixed = TRUE),
          grepl("at least two observed levels", one_level_message, fixed = TRUE))
unlink(c(chisq_fixture, missing_fixture, sparse_fixture, one_level))

# Run the chi-square example end to end with sparse data and confirm the report shows the warning.
check_sparse_report <- function() {
  root <- getwd()
  workspace <- tempfile("study-sparse-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  on.exit(setwd(root), add = TRUE, after = FALSE)
  stopifnot(all(file.copy(c("00_run.R", "r", "data"), workspace, recursive = TRUE)))
  setwd(workspace)
  tiny <- data.frame(
    subject_id = sprintf("t%02d", 1:9), treatment = rep(c("Control", "Low", "High"), each = 3),
    response = c("Yes", "Yes", "No", "Yes", "No", "No", "Yes", "Yes", "Yes")
  )
  write.csv(tiny, "data/examples/responders.csv", row.names = FALSE)
  output <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("00_run.R", "responders_chisq"),
                                     stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(output, "status"))) stop(paste(output, collapse = "\n"))
  folder <- grep("^results_", list.dirs(".", full.names = FALSE, recursive = FALSE), value = TRUE)
  stopifnot(length(folder) == 1L)
  html <- paste(readLines(file.path(folder, "report.html"), warn = FALSE), collapse = " ")
  stopifnot(grepl("Warnings:", html, fixed = TRUE), grepl("expected counts below 5", html, fixed = TRUE))
  test_csv <- read.csv(file.path(folder, "responders_chisq", "test.csv"))
  stopifnot(test_csv$cells_expected_below_5 > 0)
}
check_sparse_report()

visits <- study$analyses$visits
visit_data <- study$datasets$visits
result <- run_analysis(visit_data, visits)
visits$contrast <- rev(visits$contrast)
reversed <- run_analysis(visit_data, visits)
stopifnot(
  isTRUE(all.equal(result$tables$comparisons$estimate, -reversed$tables$comparisons$estimate)),
  isTRUE(all.equal(result$tables$comparisons$p_value, reversed$tables$comparisons$p_value)),
  identical(reversed$plot$labels$caption, reversed$annotation)
)

# ---- Check ridge tuning and overrides ----

ridge <- study$analyses$ridge
ridge_path <- study$datasets[[ridge$data]]
auto <- run_analysis(ridge_path, ridge)
ridge$lambda_override <- 10
ridge$override_reason <- "Sensitivity analysis specified before holdout evaluation."
manual <- run_analysis(ridge_path, ridge)
stopifnot(
  identical(auto$tables$tuning, manual$tables$tuning),
  identical(auto$tables$selection$recommended_lambda, manual$tables$selection$recommended_lambda),
  manual$tables$selection$used_lambda == 10,
  sum(auto$tables$tuning$fold_wins) == ridge$folds,
  grepl("Final lambda: 10", manual$plot$labels$caption, fixed = TRUE),
  grepl(ridge$override_reason, manual$methods, fixed = TRUE)
)

alternative <- study$analyses$ridge
alternative$metric <- "log_loss"
alternative$selection <- "most_fold_wins"
alternative_result <- run_analysis(ridge_path, alternative)
scores <- alternative_result$tables$tuning
ranked <- order(-scores$fold_wins, scores$mean_score, -scores$lambda)
stopifnot(alternative_result$tables$selection$used_lambda == scores$lambda[ranked[1L]])

# Changing holdout predictors must leave the training scores and recommendation fixed.
ridge_csv <- read.csv(ridge_path)
holdout_rows <- auto$tables$fold_assignments$fold == 0L
ridge_csv$measurement_a[holdout_rows] <- ridge_csv$measurement_a[holdout_rows] + 100
ridge_fixture <- tempfile(fileext = ".csv")
write.csv(ridge_csv, ridge_fixture, row.names = FALSE)
new_holdout <- run_analysis(ridge_fixture, ridge)
unlink(ridge_fixture)
stopifnot(identical(new_holdout$tables$tuning, manual$tables$tuning))
stopifnot(!identical(new_holdout$tables$holdout, manual$tables$holdout))

# ---- Check the nested classification comparison ----

compare_spec <- study$analyses$classification_compare
compare_path <- study$datasets[[compare_spec$data]]
compare_error <- function(path, spec) tryCatch(run_analysis(path, spec), error = conditionMessage)
compare_base <- run_analysis(compare_path, compare_spec)
tables <- compare_base$tables
compare_models_run <- c("ridge", "elastic_net", "pca_lda")

# Every model is assessed on the same subjects, once each, matching the fold table.
assessed <- split(tables$outer_predictions$subject_id,
                  list(tables$outer_predictions$outer_fold, tables$outer_predictions$model))
for (fold in 1:compare_spec$outer_folds) {
  members <- lapply(compare_models_run, function(model) {
    sort(assessed[[paste(fold, model, sep = ".")]])
  })
  expected <- sort(tables$outer_folds$subject_id[tables$outer_folds$outer_fold == fold])
  stopifnot(identical(members[[1]], members[[2]]), identical(members[[1]], members[[3]]),
            identical(members[[1]], expected))
}
development <- tables$outer_folds$role == "outer_assessment"
prediction_counts <- table(tables$outer_predictions$model, tables$outer_predictions$subject_id)
stopifnot(
  all(prediction_counts == 1L), ncol(prediction_counts) == sum(development),
  setequal(colnames(prediction_counts), tables$outer_folds$subject_id[development]),
  !anyNA(tables$outer_folds$outer_fold), sum(!development) == tables$holdout_metrics$n_holdout,
  # Inner folds are shared: one assignment per subject and split, not per model.
  !anyDuplicated(tables$inner_folds[c("outer_fold", "subject_id")])
)
# Final tuning uses all development subjects and none of the holdout.
stopifnot(
  !anyDuplicated(tables$holdout_tuning_folds$subject_id),
  setequal(tables$holdout_tuning_folds$subject_id, tables$outer_folds$subject_id[development]),
  setequal(tables$holdout_candidate_scores$inner_fold, seq_len(compare_spec$inner_folds)),
  all(tables$holdout_candidate_scores$model == tables$holdout_metrics$model)
)
inner_one <- tables$inner_folds[tables$inner_folds$outer_fold == 1L, ]
stopifnot(
  !any(inner_one$subject_id %in% tables$outer_predictions$subject_id[tables$outer_predictions$outer_fold == 1L]),
  tapply(tables$candidate_summary$fold_wins, tables$candidate_summary[c("outer_fold", "model")], sum) |>
    (\(wins) all(wins == compare_spec$inner_folds))(),
  all(c("mean_score", "sd_score", "fold_wins") %in% names(tables$candidate_summary)),
  all(c("mean_outer_score", "sd_outer_score") %in% names(tables$model_comparison))
)

# Outer assessment predictors must not change that split's inner scores or settings.
original <- read.csv(compare_path)
split_one <- tables$outer_folds$subject_id[tables$outer_folds$outer_fold == 1L]
changed <- original
changed$measurement_a[changed$subject_id %in% split_one] <-
  changed$measurement_a[changed$subject_id %in% split_one] + 100
changed_path <- tempfile(fileext = ".csv")
write.csv(changed, changed_path, row.names = FALSE)
changed_run <- run_analysis(changed_path, compare_spec)$tables
unlink(changed_path)
first_split <- function(table) table[table$outer_fold == 1L, ]
stopifnot(
  identical(first_split(changed_run$candidate_scores), first_split(tables$candidate_scores)),
  identical(first_split(changed_run$candidate_summary), first_split(tables$candidate_summary)),
  identical(first_split(changed_run$selected_settings), first_split(tables$selected_settings)),
  !identical(first_split(changed_run$outer_predictions), first_split(tables$outer_predictions))
)

# An override keeps the automatic recommendation and changes the setting used.
override_spec <- compare_spec
override_spec$overrides <- list(ridge = list(lambda = 10, reason = "Penalty fixed before analysis."))
override_run <- run_analysis(compare_path, override_spec)$tables
auto_ridge <- tables$selected_settings[tables$selected_settings$model == "ridge", ]
over_ridge <- override_run$selected_settings[override_run$selected_settings$model == "ridge", ]
stopifnot(
  identical(override_run$candidate_summary, tables$candidate_summary),
  identical(over_ridge$recommended_setting, auto_ridge$recommended_setting),
  all(over_ridge$used_setting == "lambda=10"), all(over_ridge$override),
  any(auto_ridge$used_setting != "lambda=10"),
  all(over_ridge$override_reason == "Penalty fixed before analysis."),
  !any(override_run$selected_settings$override[override_run$selected_settings$model != "ridge"]),
  identical(override_run$outer_predictions[override_run$outer_predictions$model != "ridge", ],
            tables$outer_predictions[tables$outer_predictions$model != "ridge", ]),
  !identical(override_run$outer_predictions$probability[override_run$outer_predictions$model == "ridge"],
             tables$outer_predictions$probability[tables$outer_predictions$model == "ridge"])
)
bad_overrides <- list(
  list(ridge = list(lambda = 7, reason = "Not in the grid.")),
  list(ridge = list(lambda = 10, reason = "")),
  list(pca_lda = list(lambda = 10, reason = "Wrong parameter.")),
  list(elastic_net = list(alpha = 0.5, lambda = 0.1))
)
for (bad_override in bad_overrides) {
  bad_spec <- compare_spec
  bad_spec$overrides <- bad_override
  stopifnot(is.character(compare_error(compare_path, bad_spec)))
}
unselected <- compare_spec
unselected$models <- c("ridge", "pca_lda")
unselected$overrides <- list(elastic_net = list(alpha = 0.5, lambda = 0.1, reason = "x"))
stopifnot(grepl("selected model", compare_error(compare_path, unselected), fixed = TRUE))

# Reruns are identical and leave the caller's random numbers alone.
set.seed(2271)
rerun <- run_analysis(compare_path, compare_spec)$tables
after_compare <- runif(1)
set.seed(2271)
stopifnot(identical(rerun, tables), identical(after_compare, runif(1)))

# The model subset, the log-loss metric, and the most-wins rule are honored.
subset_spec <- compare_spec
subset_spec$models <- c("ridge", "elastic_net")
subset_spec$metric <- "log_loss"
subset_spec$selection <- "most_fold_wins"
subset_spec$holdout <- 0
subset_run <- run_analysis(compare_path, subset_spec)$tables
stopifnot(identical(unique(subset_run$outer_scores$model), c("ridge", "elastic_net")),
          is.null(subset_run$holdout_metrics), nrow(subset_run$paired_differences) == 1L,
          !is.character(compare_error(compare_path, subset_spec)))
single <- compare_spec
single$models <- "ridge"
stopifnot(grepl("at least two", compare_error(compare_path, single), fixed = TRUE))

# Selection rule and tie-breaking on constructed inner scores (candidates simple to complex).
rank_grid <- data.frame(model = "ridge", alpha = 0, lambda = c(10, 1, 0.1), components = NA_integer_,
                        candidate = c("A", "B", "C"))
rank_scores <- data.frame(
  inner_fold = rep(1:3, times = 3), candidate = rep(c("A", "B", "C"), each = 3),
  roc_auc = c(0.6, 0.6, 0.9,  0.7, 0.7, 0.6,  0.5, 0.5, 0.95),
  log_loss = c(0.6, 0.6, 0.9,  0.7, 0.7, 0.6,  0.5, 0.5, 0.95)
)
by_mean <- compare_rank(rank_scores, rank_grid, "roc_auc", "best_mean")
by_wins <- compare_rank(rank_scores, rank_grid, "roc_auc", "most_fold_wins")
by_loss <- compare_rank(rank_scores, rank_grid, "log_loss", "best_mean")
tied <- rank_scores
tied$roc_auc <- 0.8
tied_rank <- compare_rank(tied, rank_grid, "roc_auc", "most_fold_wins")
stopifnot(
  by_mean$candidate[by_mean$recommended] == "A", identical(by_mean$fold_wins, c(0L, 2L, 1L)),
  isTRUE(all.equal(by_mean$mean_score, c(0.7, 2 / 3, 0.65))),
  by_wins$candidate[by_wins$recommended] == "B",
  by_loss$candidate[by_loss$recommended] == "C",
  tied_rank$candidate[tied_rank$recommended] == "A", identical(tied_rank$fold_wins, c(3L, 0L, 0L))
)

# Fitting rows alone define scaling and PCA: other new rows cannot change a prediction.
fit_x <- as.matrix(original[1:60, c("measurement_a", "measurement_b", "measurement_c")])
fit_y <- as.integer(original$response[1:60] == "Yes")
new_x <- as.matrix(original[61:64, c("measurement_a", "measurement_b", "measurement_c")])
shifted_x <- new_x
shifted_x[2:4, ] <- shifted_x[2:4, ] + 50
all_grids <- compare_grids(compare_spec, 3L)
for (model in compare_models_run) {
  stopifnot(isTRUE(all.equal(
    compare_predict(model, all_grids[[model]], fit_x, fit_y, new_x)[1, ],
    compare_predict(model, all_grids[[model]], fit_x, fit_y, shifted_x)[1, ]
  )))
}

# Infeasible folds, duplicate IDs, and site stratification.
many_folds <- compare_spec
many_folds$outer_folds <- 60L
stopifnot(grepl("infeasible", compare_error(compare_path, many_folds), fixed = TRUE))
many_inner <- compare_spec
many_inner$inner_folds <- 80L
stopifnot(grepl("infeasible", compare_error(compare_path, many_inner), fixed = TRUE))
duplicated_ids <- original
duplicated_ids$subject_id[2] <- duplicated_ids$subject_id[1]
duplicate_path <- tempfile(fileext = ".csv")
write.csv(duplicated_ids, duplicate_path, row.names = FALSE)
stopifnot(grepl("unique", compare_error(duplicate_path, compare_spec), fixed = TRUE))
sited <- original
sited$site <- rep(c("North", "South"), length.out = nrow(sited))
site_path <- tempfile(fileext = ".csv")
write.csv(sited, site_path, row.names = FALSE)
site_spec <- compare_spec
site_spec$site <- "site"
site_spec$holdout <- 0
site_run <- run_analysis(site_path, site_spec)$tables
site_folds <- site_run$outer_folds
stopifnot(
  all(table(site_folds$site, site_folds$outcome, site_folds$outer_fold) > 0),
  max(table(site_folds$outer_fold)) - min(table(site_folds$outer_fold)) <= 1L
)
rare_site <- sited
rare_site$site[rare_site$response == "Yes"][1:3] <- "Rare"
rare_path <- tempfile(fileext = ".csv")
write.csv(rare_site, rare_path, row.names = FALSE)
rare_message <- compare_error(rare_path, site_spec)
stopifnot(grepl("infeasible", rare_message, fixed = TRUE), grepl("Rare", rare_message, fixed = TRUE))
unlink(c(duplicate_path, site_path, rare_path))

# PCA components beyond the rank of the fitting rows are rejected clearly.
collinear <- original
collinear$measurement_c <- collinear$measurement_a + collinear$measurement_b
collinear_path <- tempfile(fileext = ".csv")
write.csv(collinear, collinear_path, row.names = FALSE)
rank_message <- compare_error(collinear_path, compare_spec)
stopifnot(grepl("rank 2", rank_message, fixed = TRUE))
fewer <- compare_spec
fewer$pca_components <- c(1, 2)
stopifnot(is.list(run_analysis(collinear_path, fewer)))
too_many <- compare_spec
too_many$pca_components <- c(1, 4)
stopifnot(grepl("number of predictors", compare_error(compare_path, too_many), fixed = TRUE))
unlink(collinear_path)

# ---- Check the tree, forest, boosting, and neural-network comparison models ----

extended_spec <- study$analyses$classification_compare_extended
extended_run <- run_analysis(compare_path, extended_spec)$tables
extended_models <- extended_spec$models
ridge_only <- compare_spec
ridge_only$models <- c("ridge", "pca_lda")
ridge_only$seed <- extended_spec$seed
ridge_only$outer_folds <- extended_spec$outer_folds
ridge_only$inner_folds <- extended_spec$inner_folds
ridge_run <- run_analysis(compare_path, ridge_only)$tables

# Every model scores the same outer assessment subjects as ridge, once each, with valid probabilities.
extended_predictions <- extended_run$outer_predictions
stopifnot(
  identical(unique(extended_predictions$model), extended_models),
  all(is.finite(extended_predictions$probability)),
  all(extended_predictions$probability >= 0 & extended_predictions$probability <= 1),
  all(table(extended_predictions$model, extended_predictions$subject_id) == 1L),
  identical(extended_run$outer_folds, ridge_run$outer_folds),
  identical(extended_run$inner_folds, ridge_run$inner_folds)
)
assessed_by <- function(model) {
  part <- extended_predictions[extended_predictions$model == model, c("subject_id", "outer_fold")]
  part[order(part$outer_fold, part$subject_id), ] |> `rownames<-`(NULL)
}
for (model in setdiff(extended_models, "ridge")) {
  stopifnot(identical(assessed_by(model), assessed_by("ridge")))
}
stopifnot(identical(sort(unique(extended_run$selected_settings$model)), sort(extended_models)),
          all(c("used_cp", "used_nrounds", "used_decay") %in% names(extended_run$selected_settings)),
          all(extended_run$candidate_summary$inner_failures == 0L))

# Positive-class mapping: probabilities rank held-out positives high, and flipping the
# training labels flips that ranking.
extended_grids <- compare_grids(extended_spec, 3L)
extended_settings <- compare_settings(extended_spec)
test_x <- as.matrix(original[61:120, c("measurement_a", "measurement_b", "measurement_c")])
test_y <- as.integer(original$response[61:120] == "Yes")
for (model in c("decision_tree", "random_forest", "boosted_tree", "neural_network")) {
  grid <- extended_grids[[model]]
  forward <- compare_predict(model, grid, fit_x, fit_y, test_x, extended_settings)
  backward <- compare_predict(model, grid, fit_x, 1L - fit_y, test_x, extended_settings)
  forward_auc <- apply(forward, 2, function(p) ridge_score(test_y, p, "roc_auc"))
  backward_auc <- apply(backward, 2, function(p) ridge_score(test_y, p, "roc_auc"))
  stopifnot(mean(forward_auc) > 0.6, mean(backward_auc) < 0.4)
}

# Forest and network fits are deterministic and leave the caller's random numbers alone.
rng_check <- function(model) {
  set.seed(7301)
  first <- compare_predict(model, extended_grids[[model]], fit_x, fit_y, new_x, extended_settings)
  state <- .Random.seed
  second <- compare_predict(model, extended_grids[[model]], fit_x, fit_y, new_x, extended_settings)
  identical(first, second) && identical(state, .Random.seed)
}
stopifnot(rng_check("random_forest"), rng_check("neural_network"), rng_check("boosted_tree"))
rm(".Random.seed", envir = globalenv())
invisible(compare_predict("neural_network", extended_grids$neural_network, fit_x, fit_y, new_x,
                          extended_settings))
stopifnot(!exists(".Random.seed", envir = globalenv(), inherits = FALSE))
set.seed(1)
different_seed <- extended_settings
different_seed$seed <- extended_settings$seed + 1L
stopifnot(!identical(
  compare_predict("random_forest", extended_grids$random_forest, fit_x, fit_y, new_x, extended_settings),
  compare_predict("random_forest", extended_grids$random_forest, fit_x, fit_y, new_x, different_seed)
))

# An override on a new model keeps the recommendation and changes the setting used.
tree_override <- extended_spec
tree_override$overrides <- list(decision_tree = list(cp = 0.01, maxdepth = 4,
                                                     reason = "Depth fixed before analysis."))
tree_override_run <- run_analysis(compare_path, tree_override)$tables
auto_tree <- extended_run$selected_settings[extended_run$selected_settings$model == "decision_tree", ]
over_tree <- tree_override_run$selected_settings[tree_override_run$selected_settings$model == "decision_tree", ]
stopifnot(
  all(over_tree$used_setting == "cp=0.01, maxdepth=4"), all(over_tree$override),
  identical(over_tree$recommended_setting, auto_tree$recommended_setting),
  all(over_tree$override_reason == "Depth fixed before analysis."),
  all(over_tree$used_cp == 0.01), all(over_tree$used_maxdepth == 4),
  identical(tree_override_run$candidate_summary, extended_run$candidate_summary),
  !any(tree_override_run$selected_settings$override[tree_override_run$selected_settings$model != "decision_tree"])
)
for (bad_override in list(
  list(decision_tree = list(cp = 0.5, maxdepth = 4, reason = "Not in the grid.")),
  list(decision_tree = list(cp = 0.01, reason = "Missing a parameter.")),
  list(neural_network = list(hidden_units = 3, decay = 0.1, reason = "Not in the grid."))
)) {
  bad_spec <- extended_spec
  bad_spec$overrides <- bad_override
  stopifnot(is.character(compare_error(compare_path, bad_spec)))
}

# Grid validation, defaults, and tie-break order.
bad_mtry <- extended_spec
bad_mtry$forest_mtry <- 4
stopifnot(grepl("forest_mtry", compare_error(compare_path, bad_mtry), fixed = TRUE))
default_grids <- compare_grids(list(models = c("decision_tree", "boosted_tree", "neural_network")), 3L)
stopifnot(
  identical(default_grids$decision_tree$candidate[1:2], c("cp=0.05, maxdepth=2", "cp=0.05, maxdepth=4")),
  identical(default_grids$boosted_tree$candidate[1], "max_depth=2, nrounds=25, learning_rate=0.1"),
  identical(default_grids$neural_network$candidate[1:2],
            c("hidden_units=2, decay=0.1", "hidden_units=2, decay=0.01")),
  identical(compare_settings(list(seed = 5L))$threads, 1L)
)

# A tree pruned to its root is a valid fit that predicts the fitting prevalence.
root_grid <- compare_grids(list(models = c("ridge", "decision_tree"), ridge_lambda = 1,
                                tree_cp = 1, tree_maxdepth = 3), 3L)$decision_tree
root_probability <- compare_predict("decision_tree", root_grid, fit_x, fit_y, new_x)
stopifnot(all(abs(root_probability - mean(fit_y)) < 1e-12))
root_spec <- extended_spec
root_spec$models <- c("ridge", "decision_tree")
root_spec$tree_cp <- 1
root_run <- run_analysis(compare_path, root_spec)$tables
root_tree <- root_run$outer_predictions[root_run$outer_predictions$model == "decision_tree", ]
stopifnot(all(tapply(root_tree$probability, root_tree$outer_fold, function(p) length(unique(p))) == 1L))

# Probabilities must be finite and in [0, 1].
for (invalid in c(1.2, -0.1, NA_real_, Inf)) {
  stopifnot(grepl("finite and in", tryCatch(
    compare_check_probability(matrix(c(0.5, invalid), 2, 1), "test", 2L, 1L),
    error = conditionMessage), fixed = TRUE))
}

# A neural network that does not converge is recorded and cannot win; stopping is clear.
unconverged <- extended_spec
unconverged$models <- c("ridge", "neural_network")
unconverged$nn_maxit <- 1L
unconverged_message <- compare_error(compare_path, unconverged)
stopifnot(grepl("No neural_network setting could be scored in every inner fold",
                unconverged_message, fixed = TRUE),
          grepl("did not converge within 1 iterations", unconverged_message, fixed = TRUE))
nn_grid <- extended_grids$neural_network
nn_scores <- compare_inner_scores("neural_network", nn_grid, fit_x, fit_y,
                                  rep(1:3, length.out = length(fit_y)), extended_settings)
failing_scores <- nn_scores
failing_scores$failure[failing_scores$candidate == nn_grid$candidate[1]] <- "did not converge"
failing_scores$roc_auc[failing_scores$candidate == nn_grid$candidate[1]] <- NA_real_
failing_scores$log_loss[failing_scores$candidate == nn_grid$candidate[1]] <- NA_real_
failing_rank <- compare_rank(failing_scores, nn_grid, "roc_auc", "best_mean")
stopifnot(
  is.na(failing_rank$rank[1]), !failing_rank$recommended[1], failing_rank$inner_failures[1] == 3L,
  sum(failing_rank$recommended) == 1L, failing_rank$fold_wins[1] == 0L, sum(failing_rank$fold_wins) == 3L
)
failing_scores$failure[] <- "did not converge"
failing_scores[c("roc_auc", "log_loss")] <- NA_real_
stopifnot(grepl("No neural_network setting", tryCatch(
  compare_rank(failing_scores, nn_grid, "roc_auc", "best_mean"), error = conditionMessage)))

# A recommended or overridden setting that fails on its final refit stops the run.
failed_refit <- matrix(0.5, 2, 2)
attr(failed_refit, "failure") <- c("", "did not converge within 500 iterations")
stopifnot(
  identical(compare_used_probability(failed_refit, nn_grid[1:2, ], 1L, "test"), c(0.5, 0.5)),
  grepl("cannot be used", tryCatch(compare_used_probability(failed_refit, nn_grid[1:2, ], 2L, "outer fold 1 refit"),
                                  error = conditionMessage), fixed = TRUE)
)
bad_override_run <- unconverged
bad_override_run$nn_maxit <- 2L
bad_override_run$overrides <- list(neural_network = list(hidden_units = 4, decay = 0.01, reason = "Fixed."))
stopifnot(is.character(compare_error(compare_path, bad_override_run)))

# ---- Check validation of observation keys ----

fixture <- tempfile(fileext = ".csv")
rows <- readLines(visit_data)
writeLines(c(rows, rows[2]), fixture)
duplicate <- tryCatch(run_analysis(fixture, visits), error = conditionMessage)
stopifnot(is.character(duplicate), grepl("Repeated observation keys", duplicate, fixed = TRUE))

# ---- Check the Git baseline ----

# Use a scratch checkout so this test cannot tag the template itself.
# Precision-recall, calibration, and threshold checks live in their own focused script.
source("tests/check_classification_evaluation.R")

check_git_baseline <- function() {
  original_directory <- getwd()
  checkout <- tempfile("study-git-")
  dir.create(checkout)
  on.exit({
    setwd(original_directory)
    unlink(checkout, recursive = TRUE)
  })
  setwd(checkout)
  git <- function(args) {
    output <- system2("git", args, stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(output, "status"))) stop(paste(output, collapse = "\n"))
    output
  }
  git(c("init", "-q"))
  git(c("config", "user.name", "StudyTest"))
  git(c("config", "user.email", "study-test@example.invalid"))
  git(c("config", "commit.gpgSign", "false"))
  git(c("commit", "-qm", "Setup", "--allow-empty"))
  first <- git_metadata()
  stopifnot(!is.na(first$commit), identical(first$first_commit, first$commit))
  git(c("commit", "-qm", "Study-specific-change", "--allow-empty"))
  later <- git_metadata()
  stopifnot(
    identical(later$first_commit, first$commit),
    identical(later$commit, git(c("rev-parse", "HEAD"))),
    !identical(later$commit, first$commit)
  )
}
if (nzchar(Sys.which("git"))) check_git_baseline()

# ---- Check the command-line runner and reports ----

# contrast: one treatment-group string. fail_endpoint: logical flag that
# substitutes a missing endpoint CSV. Returns the visits contrast estimate (numeric).
check_run <- function(contrast, fail_endpoint = FALSE) {
  root <- getwd()
  workspace <- tempfile("study-test-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  on.exit(setwd(root), add = TRUE, after = FALSE)
  stopifnot(all(file.copy(c("00_run.R", "r", "data"), workspace, recursive = TRUE)))
  setwd(workspace)
  entry <- readLines("00_run.R")
  if (contrast == "Low") {
    entry <- sub('contrast = c("High", "Control")', 'contrast = c("Low", "Control")',
                 entry, fixed = TRUE)
  }
  if (fail_endpoint) {
    entry <- sub("data/examples/endpoint.csv", "data/examples/missing.csv", entry, fixed = TRUE)
  }
  writeLines(entry, "00_run.R", useBytes = TRUE)
  output <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "00_run.R",
                                     stdout = TRUE, stderr = TRUE))
  if (fail_endpoint) {
    stopifnot(identical(attr(output, "status"), 1L))
  } else if (!is.null(attr(output, "status"))) {
    stop(paste(output, collapse = "\n"))
  }
  folder <- list.dirs(".", full.names = FALSE, recursive = FALSE)
  folder <- grep("^results_[0-9]{4}(-[0-9]{2}){2}_[0-9]{2}(-[0-9]{2}){2}$",
                 folder, value = TRUE)
  stopifnot(length(folder) == 1L)
  paths <- file.path(folder, c("report.html", "methods.md", "00_run.R", "settings.R",
                                "run-record.txt", "visits/figure.png", "visits/comparisons.csv"))
  stopifnot(all(file.exists(paths)), identical(readLines(paths[3]), readLines("00_run.R")))
  compare_files <- file.path(folder, "classification_compare",
    c("model_comparison.csv", "outer_folds.csv", "inner_folds.csv", "candidate_scores.csv",
      "candidate_summary.csv", "selected_settings.csv", "outer_predictions.csv",
      "holdout_metrics.csv", "holdout_tuning_folds.csv", "holdout_candidate_scores.csv",
      "figure.png"))
  stopifnot(all(file.exists(compare_files)))
  ridge_output <- read.csv(file.path(folder, "ridge", "selection.csv"))
  stopifnot(ridge_output$recommended_lambda == ridge_output$used_lambda)
  name <- paste(contrast, "- Control")
  comparison <- read.csv(paths[7])
  record <- dget(paths[5])
  html <- readLines(paths[1])
  stopifnot(
    identical(comparison$contrast, name),
    any(grepl(name, html, fixed = TRUE)),
    any(grepl("data:image/png;base64,", html, fixed = TRUE)),
    any(grepl(name, readLines(paths[2]), fixed = TRUE)),
    identical(dget(paths[4])$analyses$visits$contrast, c(contrast, "Control")),
    identical(record$analyses$visits$input_md5, unname(tools::md5sum(visit_data)))
  )
  if (fail_endpoint) {
    stopifnot(any(grepl("Failed: Dataset file is missing: endpoint", html, fixed = TRUE)))
  }
  comparison$estimate
}

stopifnot(!isTRUE(all.equal(check_run("High"), check_run("Low"))))
invisible(check_run("High", fail_endpoint = TRUE))
cat("Study analysis and report checks passed.\n")
