# common_helpers.R
# Purpose: Shared setting checks, CSV reading, group summaries, and plot helpers.
# Used by the Welch, Fisher, McNemar, and Spearman workflows.

# ---- Check analysis settings ----

# spec: analysis list. Returns "two.sided" (default), "less", or "greater".
check_alternative <- function(spec) {
  alternative <- spec$alternative
  if (is.null(alternative)) alternative <- "two.sided"
  if (length(alternative) != 1L || !alternative %in% c("two.sided", "less", "greater")) {
    stop("Set alternative to \"two.sided\", \"less\", or \"greater\".")
  }
  alternative
}

# spec: analysis list. Returns the confidence level, a proportion (default 0.95).
check_confidence <- function(spec) {
  confidence <- spec$confidence
  if (is.null(confidence)) confidence <- 0.95
  if (length(confidence) != 1L || !is.numeric(confidence) || !is.finite(confidence) ||
      confidence <= 0 || confidence >= 1) {
    stop("Set confidence to a number between zero and one.")
  }
  confidence
}

# spec: analysis list. Returns TRUE (default) or FALSE for the figure caption.
check_annotate <- function(spec) {
  annotate <- spec$annotate
  if (is.null(annotate)) annotate <- TRUE
  if (!isTRUE(annotate) && !isFALSE(annotate)) stop("Set annotate to TRUE or FALSE.")
  annotate
}

# ---- Read input ----

# path: one CSV path. columns: character vector of exact CSV headers.
# names: character vector of internal names, one per column.
# Returns a data frame of character columns with the internal names.
read_study_csv <- function(path, columns, names) {
  if (length(columns) != length(names) || anyDuplicated(columns) || !is.character(columns)) {
    stop("Set a distinct CSV column for every role in this analysis.")
  }
  raw <- readr::read_csv(
    path, col_types = readr::cols(.default = readr::col_character()), progress = FALSE
  )
  if (nrow(readr::problems(raw))) stop("CSV has parsing problems.")
  if (!all(columns %in% names(raw))) {
    stop("Missing columns: ", paste(setdiff(columns, names(raw)), collapse = ", "))
  }
  data <- as.data.frame(raw[columns])
  names(data) <- names
  data
}

# values: character vector. label: column name for messages.
# Returns numeric values; blanks stay NA and anything else non-finite is an error.
parse_numeric <- function(values, label) {
  numbers <- suppressWarnings(as.numeric(values))
  if (any(!is.na(values) & !is.finite(numbers))) {
    stop(label, " values must be finite numbers or missing.")
  }
  numbers
}

# ---- Summaries and plots ----

# data: data frame with numeric value and factor group.
# Returns one row per group with n, mean, and standard deviation.
summarize_groups <- function(data) {
  groups <- levels(data$group)
  data.frame(
    group = groups,
    n = vapply(groups, function(g) sum(data$group == g), integer(1)),
    mean = vapply(groups, function(g) mean(data$value[data$group == g]), numeric(1)),
    sd = vapply(groups, function(g) stats::sd(data$value[data$group == g]), numeric(1)),
    row.names = NULL
  )
}

# data: data frame with numeric value and factor group. Returns a ggplot.
group_plot <- function(data) {
  ggplot2::ggplot(data, ggplot2::aes(group, value, color = group)) +
    ggplot2::geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
    ggplot2::geom_point(position = ggplot2::position_jitter(width = 0.13, seed = 42),
                        show.legend = FALSE) +
    ggplot2::labs(x = NULL)
}

# plot: a ggplot. y_label: one string. caption: one string or NULL.
# Returns the plot with the template theme and caption.
finish_plot <- function(plot, y_label, caption) {
  plot + ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(y = y_label, caption = caption) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
}

# p: numeric p-value. Returns a short printable string.
format_p <- function(p) format.pval(p, digits = 3, eps = 0.001)

# ---- Reproducible randomness ----

# seed: one integer. code: expression evaluated after set.seed(seed).
# Returns the value of code and restores the caller's random number state.
with_fixed_seed <- function(seed, code) {
  global <- globalenv()
  had_seed <- exists(".Random.seed", envir = global, inherits = FALSE)
  if (had_seed) saved_seed <- get(".Random.seed", envir = global, inherits = FALSE)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", saved_seed, envir = global)
    } else if (exists(".Random.seed", envir = global, inherits = FALSE)) {
      rm(".Random.seed", envir = global)
    }
  })
  set.seed(seed)
  code
}
