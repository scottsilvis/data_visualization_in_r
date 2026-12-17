# ridge_analysis.R
# Purpose: Tune ridge logistic regression on training folds, then score a holdout.
# Inputs: A CSV with unique IDs, a binary outcome, and numeric predictors.
# Outputs: Fold assignments, tuning scores, model settings, and holdout metrics.

# ---- Read and validate inputs ----

# path: one CSV filename. spec: analysis settings from 00_run.R.
# Returns a list with IDs, binary outcomes (0/1), and a numeric predictor matrix.
read_ridge_data <- function(path, spec) {
  headers <- c(spec$id, spec$outcome, spec$predictors)
  if (length(spec$predictors) < 2L || anyDuplicated(headers)) {
    stop("Use distinct ID and outcome columns and at least two numeric predictors.")
  }
  data <- readr::read_csv(
    path, col_types = readr::cols(.default = readr::col_character()), progress = FALSE
  )
  if (nrow(readr::problems(data))) stop("CSV has parsing problems.")
  if (!all(headers %in% names(data))) {
    stop("Missing columns: ", paste(setdiff(headers, names(data)), collapse = ", "))
  }
  id <- data[[spec$id]]
  if (anyNA(id) || anyDuplicated(id)) stop("One row per unique, non-missing subject ID is required.")
  outcome <- data[[spec$outcome]]
  if (anyNA(outcome) || length(unique(outcome)) != 2L || !spec$positive %in% outcome) {
    stop("Use two non-missing outcome levels and declare the positive level.")
  }
  predictors <- lapply(data[spec$predictors], function(column) {
    suppressWarnings(as.numeric(column))
  })
  x <- as.matrix(as.data.frame(predictors))
  if (any(!is.finite(x))) stop("Ridge predictors must be numeric and finite for every subject.")
  list(id = id, y = as.integer(outcome == spec$positive), x = x)
}

# ---- Construct and score the resamples ----

# y: binary integer vector. spec: seed, holdout fraction, and fold count.
# Returns integer assignments. Fold 0 is the separate holdout.
ridge_folds <- function(y, spec) {
  if (length(spec$folds) != 1L || !is.finite(spec$folds) ||
      spec$folds < 2 || spec$folds != floor(spec$folds)) {
    stop("Set folds to a whole number of at least two.")
  }
  if (length(spec$holdout) != 1L || !is.finite(spec$holdout) ||
      spec$holdout <= 0 || spec$holdout >= 1) {
    stop("Set holdout to a proportion between zero and one.")
  }
  set.seed(spec$seed)
  fold <- integer(length(y))
  for (outcome in c(0L, 1L)) {
    rows <- which(y == outcome)
    holdout_count <- max(1L, floor(length(rows) * spec$holdout))
    training_count <- length(rows) - holdout_count
    if (training_count < spec$folds) {
      stop("Each class needs at least one subject in the holdout and in every training fold.")
    }
    shuffled <- sample(rows)
    train_rows <- shuffled[seq_len(training_count)]
    fold[train_rows] <- rep(seq_len(spec$folds), length.out = training_count)
  }
  fold
}

# actual: binary vector. predicted: positive-class probabilities of equal length.
# Returns one numeric score. Larger AUC and smaller log loss are better.
ridge_score <- function(actual, predicted, metric) {
  if (metric == "roc_auc") {
    positive <- sum(actual)
    negative <- length(actual) - positive
    ranks <- rank(predicted, ties.method = "average")
    return((sum(ranks[actual == 1L]) - positive * (positive + 1) / 2) /
           (positive * negative))
  }
  probability <- pmax(1e-15, pmin(1 - 1e-15, predicted))
  -mean(actual * log(probability) + (1 - actual) * log1p(-probability))
}

# input: validated ridge data. train: logical row selector.
# lambda: descending numeric grid. Returns a fitted glmnet path.
fit_ridge_path <- function(input, train, lambda) {
  fit <- glmnet::glmnet(input$x[train, , drop = FALSE], input$y[train],
                        family = "binomial", alpha = 0, lambda = lambda)
  if (!identical(unname(fit$lambda), lambda)) {
    stop("The ridge fit did not return the full lambda grid.")
  }
  fit
}

# ---- Fit and report one ridge analysis ----

# Returns the same report fields as the statistical workflows.
run_ridge <- function(path, spec) {
  if (!spec$metric %in% c("roc_auc", "log_loss")) stop("Choose roc_auc or log_loss.")
  if (!spec$selection %in% c("best_mean", "most_fold_wins")) {
    stop("Choose best_mean or most_fold_wins.")
  }
  if (!is.numeric(spec$lambda_grid) || length(unique(spec$lambda_grid)) < 2L ||
      any(!is.finite(spec$lambda_grid)) || any(spec$lambda_grid <= 0)) {
    stop("Provide at least two distinct positive lambda candidates.")
  }
  lambda <- sort(unique(as.numeric(spec$lambda_grid)), decreasing = TRUE)
  override <- spec$lambda_override
  if (!is.null(override) && (length(override) != 1L || !is.numeric(override) ||
                             !override %in% lambda)) {
    stop("Set lambda_override to NULL or one value in lambda_grid.")
  }

  input <- read_ridge_data(path, spec)
  fold <- ridge_folds(input$y, spec)
  scores <- matrix(NA_real_, nrow = spec$folds, ncol = length(lambda))
  wins <- integer(length(lambda))
  score_direction <- 1
  if (spec$metric == "log_loss") score_direction <- -1
  for (number in seq_len(spec$folds)) {
    train <- fold != 0L & fold != number
    validate <- fold == number
    # glmnet estimates standardization from this fold's training rows.
    fit <- fit_ridge_path(input, train, lambda)
    probability <- predict(fit, input$x[validate, , drop = FALSE],
                           s = lambda, type = "response")
    scores[number, ] <- apply(probability, 2, function(value) {
      ridge_score(input$y[validate], value, spec$metric)
    })
    winner <- which.max(score_direction * scores[number, ])
    wins[winner] <- wins[winner] + 1L
  }
  tuning <- data.frame(lambda = lambda, mean_score = colMeans(scores),
                       sd_score = apply(scores, 2, stats::sd), fold_wins = wins)
  ranking <- order(-score_direction * tuning$mean_score, -lambda)
  if (spec$selection == "most_fold_wins") {
    ranking <- order(-wins, -score_direction * tuning$mean_score, -lambda)
  }
  recommended <- lambda[ranking[1L]]
  used <- recommended
  if (!is.null(override)) used <- override
  reason <- spec$override_reason
  if (is.null(reason)) reason <- ""

  train <- fold != 0L
  fit <- fit_ridge_path(input, train, lambda)
  probability <- as.numeric(predict(fit, input$x[!train, , drop = FALSE],
                                    s = used, type = "response"))
  holdout <- data.frame(
    subjects = sum(!train), positive = sum(input$y[!train]),
    roc_auc = ridge_score(input$y[!train], probability, "roc_auc"),
    log_loss = ridge_score(input$y[!train], probability, "log_loss")
  )
  selection <- data.frame(metric = spec$metric, rule = spec$selection, seed = spec$seed,
                          recommended_lambda = recommended, used_lambda = used,
                          override = !is.null(override), override_reason = reason)
  fold_scores <- data.frame(
    fold = rep(seq_len(spec$folds), times = length(lambda)),
    lambda = rep(lambda, each = spec$folds), score = as.vector(scores)
  )
  caption <- sprintf("Recommended lambda: %g | Final lambda: %g", recommended, used)
  plot <- ggplot2::ggplot(tuning, ggplot2::aes(lambda, mean_score)) +
    ggplot2::geom_line() + ggplot2::geom_point() + ggplot2::scale_x_log10() +
    ggplot2::geom_vline(xintercept = used, linetype = "dashed") +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(x = "Lambda", y = paste("Mean CV", spec$metric), caption = caption)
  methods <- sprintf(paste(
    "Ridge logistic regression predicted %s (positive level: %s) from %d numeric predictors.",
    "Subjects were stratified by outcome into a training set (%d subjects) and holdout (%d subjects)",
    "using seed %d. Lambda was tuned using %d stratified folds and %s with the %s rule.",
    "Predictors were standardized within each fit. The final model was refit on the training set",
    "and evaluated on the separate holdout. The recommended lambda was %g and the final fit used %g."
  ), spec$outcome, spec$positive, ncol(input$x), sum(train), sum(!train), spec$seed,
  spec$folds, spec$metric, spec$selection, recommended, used)
  if (!is.null(override)) {
    methods <- paste(methods, "A manual override was applied.", reason)
  }
  list(
    tables = list(
      tuning = tuning, fold_scores = fold_scores,
      fold_assignments = data.frame(subject_id = input$id, fold = fold),
      selection = selection, holdout = holdout
    ),
    plot = plot, annotation = caption, methods = paste(methods, spec$notes)
  )
}
