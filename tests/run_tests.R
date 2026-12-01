# run_tests.R
# Purpose: Check both model workflows and verify the outputs from the study runner.
# Run from the study repository root: Rscript tests/run_tests.R
# Uses committed synthetic CSVs and writes integration outputs in temporary folders.

# ---- Check analysis outputs ----
source("00_run.R")
source("r/study_analysis.R")
source("r/ridge_analysis.R")
source("r/common_helpers.R")
source("r/independent_analysis.R")
source("r/paired_analysis.R")
source("r/correlation_analysis.R")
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

# ---- Check validation of observation keys ----

fixture <- tempfile(fileext = ".csv")
rows <- readLines(visit_data)
writeLines(c(rows, rows[2]), fixture)
duplicate <- tryCatch(run_analysis(fixture, visits), error = conditionMessage)
stopifnot(is.character(duplicate), grepl("Repeated observation keys", duplicate, fixed = TRUE))

# ---- Check the Git baseline ----

# Use a scratch checkout so this test cannot tag the template itself.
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
