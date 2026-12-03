# correlation_analysis.R
# Purpose: Spearman rank correlation with a percentile bootstrap interval.
# Input: One CSV path (one row per subject) and one named analysis list from 00_run.R.
# Output: Tables, scatterplot, caption text, and methods prose in the run_analysis() format.

# ---- Bootstrap interval ----

# x, y: numeric vectors of equal length (complete subjects).
# replicates: number of bootstrap resamples. confidence: proportion.
# seed: one integer. Whole subject rows are resampled with replacement.
# Returns the percentile interval, the usable and unusable replicate counts,
# and the usable bootstrap rho values. A resample is unusable when x or y is
# constant, which leaves Spearman rho undefined.
spearman_bootstrap <- function(x, y, replicates, confidence, seed) {
  subjects <- length(x)
  rho_values <- with_fixed_seed(seed, {
    vapply(seq_len(replicates), function(i) {
      rows <- sample.int(subjects, subjects, replace = TRUE)
      if (length(unique(x[rows])) < 2L || length(unique(y[rows])) < 2L) return(NA_real_)
      stats::cor(x[rows], y[rows], method = "spearman")
    }, numeric(1))
  })
  usable <- rho_values[!is.na(rho_values)]
  if (length(usable) < 2L) stop("Too few usable bootstrap replicates to form an interval.")
  tail <- (1 - confidence) / 2
  list(
    lower = unname(stats::quantile(usable, tail, type = 7)),
    upper = unname(stats::quantile(usable, 1 - tail, type = 7)),
    usable = length(usable), unusable = replicates - length(usable), rho_values = usable
  )
}

# ---- Prepare two measurements per subject (shared) ----

# path: one CSV path, one row per subject. spec: analysis list with id (exact header).
# x_column, y_column: exact headers of the two numeric measurements.
# Returns a list with:
#   analyzed: data frame of complete subjects (id, x, y)
#   all_rows: data frame of every input row (id, x, y; NA where missing)
#   complete: logical vector over all_rows
#   subjects: one-row count table (input, complete, excluded, missing per column)
#   excluded: data frame of excluded subjects (id, reason); zero rows if none
prepare_measurement_pairs <- function(path, spec, x_column, y_column) {
  if (length(x_column) != 1L || length(y_column) != 1L) stop("Set one column for each measurement.")
  data <- read_study_csv(path, c(spec$id, x_column, y_column), c("id", "x", "y"))
  if (anyNA(data$id)) stop("ID values must be present.")
  if (anyDuplicated(data$id)) stop("Repeated observation keys: id")
  data$x <- parse_numeric(data$x, x_column)
  data$y <- parse_numeric(data$y, y_column)
  complete <- !is.na(data$x) & !is.na(data$y)
  missing_x <- is.na(data$x[!complete])
  missing_y <- is.na(data$y[!complete])
  excluded <- data.frame(
    id = data$id[!complete],
    reason = ifelse(missing_x & missing_y, paste("missing", x_column, "and", y_column),
                    ifelse(missing_x, paste("missing", x_column), paste("missing", y_column)))
  )
  subjects <- data.frame(
    input_rows = nrow(data), complete_subjects = sum(complete),
    excluded_subjects = sum(!complete), missing_x = sum(is.na(data$x)), missing_y = sum(is.na(data$y))
  )
  names(subjects)[4:5] <- paste0("missing_", c(x_column, y_column))
  list(analyzed = data[complete, , drop = FALSE], all_rows = data, complete = complete,
       subjects = subjects, excluded = excluded)
}

# analyzed: data frame with numeric columns x and y. x_label, y_label: column
# headers for messages. what: the quantity that would be undefined.
# Stops when either measurement is constant.
check_not_constant <- function(analyzed, x_label, y_label, what) {
  labels <- c(x = x_label, y = y_label)
  for (column in c("x", "y")) {
    if (length(unique(analyzed[[column]])) < 2L) {
      stop(labels[[column]], " is constant among complete subjects, so ", what, " is undefined.")
    }
  }
}

# ---- Run the Spearman analysis ----

# path: one CSV path. spec: analysis list with id, x, y (exact CSV headers),
# confidence (proportion), bootstrap_replicates (whole number, at least 100),
# seed (one integer), and annotate (TRUE or FALSE).
# Returns tables, plot, annotation, diagnostic (NULL), and methods.
run_spearman <- function(path, spec) {
  confidence <- check_confidence(spec)
  annotate <- check_annotate(spec)
  replicates <- spec$bootstrap_replicates
  if (is.null(replicates)) replicates <- 2000L
  if (length(replicates) != 1L || !is.numeric(replicates) || replicates != round(replicates) ||
      replicates < 100) {
    stop("Set bootstrap_replicates to a whole number of at least 100.")
  }
  seed <- spec$seed
  if (length(seed) != 1L || !is.numeric(seed) || seed != round(seed)) stop("Set seed to one integer.")

  input <- prepare_measurement_pairs(path, spec, spec$x, spec$y)
  analyzed <- input$analyzed
  subjects <- input$subjects
  excluded <- input$excluded
  data <- input$all_rows
  complete <- input$complete
  if (nrow(analyzed) < 3L) stop("At least three complete subjects are required.")
  check_not_constant(analyzed, spec$x, spec$y, "Spearman correlation")

  test <- stats::cor.test(analyzed$x, analyzed$y, method = "spearman", exact = FALSE)
  boot <- spearman_bootstrap(analyzed$x, analyzed$y, replicates, confidence, seed)
  correlation <- data.frame(
    x = spec$x, y = spec$y, n_complete = nrow(analyzed), rho = unname(test$estimate),
    p_value = test$p.value, lower = boot$lower, upper = boot$upper, confidence = confidence,
    bootstrap_replicates = replicates, unusable_replicates = boot$unusable, seed = seed
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("Spearman rho %.3g (%g%% bootstrap CI %.3g to %.3g), approximate p %s, n = %d",
                          correlation$rho, confidence * 100, correlation$lower, correlation$upper,
                          format_p(correlation$p_value), correlation$n_complete)
  }
  plot <- ggplot2::ggplot(analyzed, ggplot2::aes(x, y)) +
    ggplot2::geom_point(alpha = 0.7) + ggplot2::labs(x = spec$x)
  plot <- finish_plot(plot, spec$y, annotation)
  list(
    tables = list(subjects = subjects, excluded_subjects = excluded, correlation = correlation),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "The monotonic association between %s and %s was assessed with Spearman rank correlation",
        "(stats::cor.test, method = \"spearman\", exact = FALSE), which uses a t-distribution",
        "approximation for the p-value and handles ties through average ranks."
      ), spec$x, spec$y),
      sprintf("%d of %d subjects had both measurements and were analyzed; %d were excluded for missing values.",
              nrow(analyzed), nrow(data), sum(!complete)),
      sprintf(paste(
        "A %g%% percentile bootstrap interval for rho used %d resamples of whole subject rows with",
        "seed %d. %d resamples were unusable because a measurement was constant and were omitted;",
        "the interval uses the remaining %d."
      ), confidence * 100, replicates, as.integer(seed), boot$unusable, boot$usable),
      "The result describes association, not causation.",
      spec$notes
    )
  )
}

# ---- Pearson correlation ----

# path: one CSV path (one row per subject). spec: analysis list with id, x, y
# (exact headers), confidence (proportion, default 0.95), and annotate.
# Returns tables, plot, annotation, diagnostic (NULL), and methods.
run_pearson <- function(path, spec) {
  confidence <- check_confidence(spec)
  annotate <- check_annotate(spec)
  input <- prepare_measurement_pairs(path, spec, spec$x, spec$y)
  analyzed <- input$analyzed
  if (nrow(analyzed) < 4L) {
    stop("At least four complete subjects are required for the Pearson confidence interval.")
  }
  check_not_constant(analyzed, spec$x, spec$y, "Pearson correlation")
  test <- stats::cor.test(analyzed$x, analyzed$y, method = "pearson", conf.level = confidence)
  correlation <- data.frame(
    x = spec$x, y = spec$y, n_complete = nrow(analyzed), r = unname(test$estimate),
    lower = test$conf.int[1], upper = test$conf.int[2], confidence = confidence,
    t_statistic = unname(test$statistic), df = unname(test$parameter), p_value = test$p.value
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("Pearson r %.3g (%g%% CI %.3g to %.3g), t(%g) = %.3g, p %s, n = %d",
                          correlation$r, confidence * 100, correlation$lower, correlation$upper,
                          correlation$df, correlation$t_statistic, format_p(correlation$p_value),
                          correlation$n_complete)
  }
  plot <- ggplot2::ggplot(analyzed, ggplot2::aes(x, y)) +
    ggplot2::geom_point(alpha = 0.7) + ggplot2::labs(x = spec$x)
  plot <- finish_plot(plot, spec$y, annotation)
  list(
    tables = list(subjects = input$subjects, excluded_subjects = input$excluded,
                  correlation = correlation),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "The linear association between %s and %s was assessed with Pearson's correlation",
        "(stats::cor.test, method = \"pearson\"). The %g%% confidence interval uses the Fisher",
        "z transformation and, like the p-value, assumes approximately bivariate normal data;",
        "the coefficient is sensitive to outliers and does not capture non-linear association."
      ), spec$x, spec$y, confidence * 100),
      sprintf("%d of %d subjects had both measurements and were analyzed; %d were excluded for missing values.",
              nrow(analyzed), input$subjects$input_rows, input$subjects$excluded_subjects),
      "The result describes association, not causation.",
      spec$notes
    )
  )
}

# ---- Bland-Altman agreement ----

# path: one CSV path (one pair of measurements per subject, same units).
# spec: analysis list with id, first, second (exact headers; the difference is
# first minus second), and annotate.
# Returns tables, plot, annotation, diagnostic (NULL), and methods.
run_bland_altman <- function(path, spec) {
  annotate <- check_annotate(spec)
  input <- prepare_measurement_pairs(path, spec, spec$first, spec$second)
  if (nrow(input$analyzed) < 3L) stop("At least three complete pairs are required.")
  pairs <- data.frame(
    id = input$analyzed$id, first = input$analyzed$x, second = input$analyzed$y,
    mean = (input$analyzed$x + input$analyzed$y) / 2,
    difference = input$analyzed$x - input$analyzed$y
  )
  multiplier <- 1.96
  bias <- mean(pairs$difference)
  sd_difference <- stats::sd(pairs$difference)
  lower_limit <- bias - multiplier * sd_difference
  upper_limit <- bias + multiplier * sd_difference
  direction <- paste(spec$first, "-", spec$second)
  agreement <- data.frame(
    difference = direction, n_complete = nrow(pairs), bias = bias, sd_difference = sd_difference,
    lower_limit = lower_limit, upper_limit = upper_limit, limit_multiplier = multiplier
  )
  limits_text <- sprintf("%.3g to %.3g (bias %s 1.96 SD)", lower_limit, upper_limit, "\u00b1")
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("Bias (%s) %.3g; 95%% limits of agreement %s; n = %d",
                          direction, bias, limits_text, nrow(pairs))
  }
  plot <- ggplot2::ggplot(pairs, ggplot2::aes(mean, difference)) +
    ggplot2::geom_point(alpha = 0.7) +
    ggplot2::geom_hline(yintercept = bias) +
    ggplot2::geom_hline(yintercept = c(lower_limit, upper_limit), linetype = "dashed") +
    ggplot2::annotate("text", x = max(pairs$mean), y = c(upper_limit, bias, lower_limit),
                      label = c(sprintf("Upper limit of agreement: %.3g", upper_limit),
                                sprintf("Mean bias: %.3g", bias),
                                sprintf("Lower limit of agreement: %.3g", lower_limit)),
                      hjust = 1, vjust = -0.5, size = 3) +
    ggplot2::labs(x = sprintf("Mean of %s and %s", spec$first, spec$second))
  plot <- finish_plot(plot, sprintf("Difference (%s)", direction), annotation)
  list(
    tables = list(subjects = input$subjects, excluded_subjects = input$excluded,
                  agreement = agreement, differences = pairs),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "Agreement between %s and %s was assessed with a Bland-Altman analysis, with one pair per",
        "subject and both measurements in the same units. Each difference is %s. The mean bias is",
        "the mean difference and the 95%% limits of agreement are the bias plus or minus 1.96",
        "standard deviations of the differences."
      ), spec$first, spec$second, direction),
      sprintf("%d of %d subjects had both measurements and were analyzed; %d were excluded for missing values.",
              nrow(pairs), input$subjects$input_rows, input$subjects$excluded_subjects),
      sprintf("The bias was %.3g and the SD of differences %.3g; the lower limit of agreement was %.3g and the upper limit of agreement %.3g.",
              bias, sd_difference, lower_limit, upper_limit),
      paste(
        "The limits describe where about 95% of individual differences are expected to fall only if",
        "the differences are approximately normal, independent across subjects, and have a bias and",
        "spread that do not change with the measurement level; inspect the plot for trends or funnel",
        "shapes. Whether the limits are acceptable is a clinical or scientific judgment, and the",
        "limits themselves are estimates with sampling uncertainty."
      ),
      spec$notes
    )
  )
}
