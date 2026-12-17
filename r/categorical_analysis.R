# categorical_analysis.R
# Purpose: Pearson chi-square test of independence for two categorical variables.
# Input: One CSV path (one row per subject) and one named analysis list from 00_run.R.
# Output: Tables, plot, caption text, and methods prose in the run_analysis() format.
# For sparse 2x2 tables use fisher_exact instead.

# ---- Chi-square test of independence ----

# path: one CSV path, one row per subject with unique IDs.
# spec: analysis list with id, row, column (exact headers of the two categorical
#   variables), optional row_levels and column_levels (character vectors that fix
#   the display order and must cover every observed value; NULL sorts observed
#   values alphabetically), and annotate (TRUE or FALSE).
# Returns tables, plot, annotation, diagnostic (NULL), and methods. Issues an R
# warning when any expected count is below 5, which the report shows.
run_chisq <- function(path, spec) {
  annotate <- check_annotate(spec)
  data <- read_study_csv(path, c(spec$id, spec$row, spec$column), c("id", "row", "column"))
  if (anyNA(data$id)) stop("ID values must be present.")
  if (anyDuplicated(data$id)) stop("Repeated observation keys: id")
  complete <- !is.na(data$row) & !is.na(data$column)
  missing_row <- is.na(data$row[!complete])
  missing_column <- is.na(data$column[!complete])
  excluded <- data.frame(
    id = data$id[!complete],
    reason = ifelse(missing_row & missing_column, paste("missing", spec$row, "and", spec$column),
                    ifelse(missing_row, paste("missing", spec$row), paste("missing", spec$column)))
  )
  subjects <- data.frame(
    input_rows = nrow(data), complete_subjects = sum(complete), excluded_subjects = sum(!complete),
    missing_row = sum(is.na(data$row)), missing_column = sum(is.na(data$column))
  )
  names(subjects)[4:5] <- paste0("missing_", c(spec$row, spec$column))
  data <- data[complete, , drop = FALSE]

  row_levels <- category_levels(data$row, spec$row_levels, spec$row)
  column_levels <- category_levels(data$column, spec$column_levels, spec$column)
  observed <- table(factor(data$row, levels = row_levels), factor(data$column, levels = column_levels))
  empty_rows <- row_levels[rowSums(observed) == 0]
  empty_columns <- column_levels[colSums(observed) == 0]
  if (length(empty_rows) || length(empty_columns)) {
    stop("The table has an empty margin (no subjects in: ",
         paste(c(empty_rows, empty_columns), collapse = ", "),
         "), so expected counts are zero. Remove those levels or check the data.")
  }
  if (nrow(observed) < 2L || ncol(observed) < 2L) {
    stop("Each variable needs at least two observed levels for a test of independence.")
  }

  # Pearson test without continuity correction; sparse cells are reported below.
  test <- suppressWarnings(stats::chisq.test(observed, correct = FALSE))
  expected <- test$expected
  cells <- expand.grid(row_level = row_levels, column_level = column_levels,
                       stringsAsFactors = FALSE)
  cells$observed <- as.vector(observed)
  cells$expected <- as.vector(expected)
  cells$standardized_residual <- as.vector(test$stdres)
  cells$expected_below_5 <- cells$expected < 5
  sparse_cells <- sum(cells$expected_below_5)
  sparse_message <- ""
  if (sparse_cells > 0L) {
    sparse_message <- sprintf(
      "%d of %d cells have expected counts below 5 (minimum %.2f), so the chi-square approximation may be unreliable. %s",
      sparse_cells, nrow(cells), min(expected),
      if (all(dim(observed) == 2L)) "For sparse 2x2 tables use the fisher_exact workflow."
      else "Consider combining levels or using an exact method."
    )
    warning(sparse_message, call. = FALSE)
  }
  result <- data.frame(
    test = "Pearson chi-square (correct = FALSE)", row_variable = spec$row,
    column_variable = spec$column, n = sum(observed), rows = nrow(observed),
    columns = ncol(observed), chi_square = unname(test$statistic), df = unname(test$parameter),
    p_value = test$p.value, min_expected = min(expected), cells_expected_below_5 = sparse_cells,
    sparse_warning = sparse_message
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("Chi-square(%g) = %.3g, p %s, n = %d%s", result$df, result$chi_square,
                          format_p(result$p_value), result$n,
                          if (sparse_cells) sprintf("; %d cells with expected count < 5", sparse_cells) else "")
  }
  plot <- ggplot2::ggplot(cells, ggplot2::aes(row_level, observed, fill = column_level)) +
    ggplot2::geom_col(position = "fill") +
    ggplot2::scale_x_discrete(limits = row_levels) +
    ggplot2::labs(x = spec$row, fill = spec$column)
  plot <- finish_plot(plot, sprintf("Proportion within %s", spec$row), annotation)
  list(
    tables = list(subjects = subjects, excluded_subjects = excluded, cells = cells, test = result),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "The association between %s and %s was tested with Pearson\'s chi-square test of",
        "independence (stats::chisq.test with correct = FALSE, so no continuity correction) on the",
        "%d x %d table of %d subjects."
      ), spec$row, spec$column, nrow(observed), ncol(observed), sum(observed)),
      sprintf("%d of %d subjects had both values and were analyzed; %d were excluded for missing values.",
              subjects$complete_subjects, subjects$input_rows, subjects$excluded_subjects),
      "Standardized residuals are (observed - expected) / sqrt(expected x (1 - row share) x (1 - column share)).",
      if (sparse_cells) sparse_message else
        "All expected counts were at least 5. Use fisher_exact for sparse 2x2 data.",
      spec$notes
    )
  )
}

# values: character vector of observed values (no NA). declared: NULL or a character
# vector of levels. label: column header for messages.
# Returns the levels in display order; declared levels must cover every value.
category_levels <- function(values, declared, label) {
  if (is.null(declared)) return(sort(unique(values)))
  if (!is.character(declared) || anyNA(declared) || anyDuplicated(declared)) {
    stop("Set the levels for ", label, " to unique labels, or NULL.")
  }
  unlisted <- setdiff(unique(values), declared)
  if (length(unlisted)) {
    stop(label, " has values not listed in its levels: ", paste(unlisted, collapse = ", "))
  }
  declared
}
