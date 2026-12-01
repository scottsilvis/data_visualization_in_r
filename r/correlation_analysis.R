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

# ---- Run the analysis ----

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

  data <- read_study_csv(path, c(spec$id, spec$x, spec$y), c("id", "x", "y"))
  if (anyNA(data$id)) stop("ID values must be present.")
  if (anyDuplicated(data$id)) stop("Repeated observation keys: id")
  data$x <- parse_numeric(data$x, spec$x)
  data$y <- parse_numeric(data$y, spec$y)
  complete <- !is.na(data$x) & !is.na(data$y)
  excluded <- data.frame(
    id = data$id[!complete],
    reason = ifelse(is.na(data$x[!complete]) & is.na(data$y[!complete]),
                    paste("missing", spec$x, "and", spec$y),
                    ifelse(is.na(data$x[!complete]), paste("missing", spec$x), paste("missing", spec$y)))
  )
  subjects <- data.frame(
    input_rows = nrow(data), complete_subjects = sum(complete),
    excluded_subjects = sum(!complete), missing_x = sum(is.na(data$x)), missing_y = sum(is.na(data$y))
  )
  names(subjects)[4:5] <- paste0("missing_", c(spec$x, spec$y))
  analyzed <- data[complete, , drop = FALSE]
  if (nrow(analyzed) < 3L) stop("At least three complete subjects are required.")
  for (column in c("x", "y")) {
    if (length(unique(analyzed[[column]])) < 2L) {
      stop(spec[[column]], " is constant among complete subjects, so Spearman correlation is undefined.")
    }
  }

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
