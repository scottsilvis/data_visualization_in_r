# run_tests.R
# Purpose: Check both model workflows and verify the outputs from the study runner.
# Run from the study repository root: Rscript tests/run_tests.R
# Uses committed synthetic CSVs and writes integration outputs in temporary folders.

# ---- Check analysis outputs ----
source("00_run.R")
source("r/study_analysis.R")
source("r/ridge_analysis.R")
source("r/paired_analysis.R")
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
