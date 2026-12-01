# classification_compare.R
# Purpose: Compare ridge, elastic-net, and PCA + LDA classifiers with nested,
#   stratified cross-validation.
# Inputs: A CSV with one row per subject (unique IDs), a binary outcome, numeric
#   predictors, and an optional site column. See data/README.md.
# Outputs: Fold assignments, inner candidate scores, selected settings by outer
#   split, outer assessment predictions and scores, and a model comparison.
# Uses scoring from ridge_analysis.R (ridge_score) and seeding from common_helpers.R.
#
# Design in brief
#   Outer folds: every model is assessed on the same outer assessment subjects.
#   Inner folds: within each outer training set, one set of inner folds is shared
#     by all models and candidate settings. Settings are chosen from inner scores only.
#   Preprocessing: scaling (glmnet) and PCA (prcomp) are fitted on the fitting rows
#     of each split and then applied to the validation or assessment rows.
#   Optional holdout: rows set aside first, never used for tuning or model choice.

# Models in the order they are reported by default.
compare_models <- c("ridge", "elastic_net", "pca_lda")

# ---- Validate settings and build candidate grids ----

# values: numeric vector. label: setting name for messages. upper: largest allowed value.
# Returns the sorted unique values after checking they are finite and positive.
compare_positive_values <- function(values, label, upper = Inf) {
  if (!is.numeric(values) || !length(values) || any(!is.finite(values)) ||
      any(values <= 0) || any(values > upper)) {
    stop("Set ", label, " to positive finite numbers",
         if (is.finite(upper)) paste0(" no larger than ", upper), ".")
  }
  sort(unique(as.numeric(values)))
}

# spec: analysis list from 00_run.R. n_predictors: number of predictor columns.
# Returns a named list with one candidate data frame per selected model. Candidates
# are ordered from simplest to most flexible (the tie-break order): larger lambda
# first, then larger alpha, and fewer PCA components first.
compare_grids <- function(spec, n_predictors) {
  models <- spec$models
  if (is.null(models)) models <- compare_models
  if (!is.character(models) || length(models) < 2L || anyDuplicated(models) ||
      !all(models %in% compare_models)) {
    stop("Set models to at least two of: ", paste(compare_models, collapse = ", "), ".")
  }
  empty <- function(model, n) data.frame(
    model = rep(model, n), alpha = rep(NA_real_, n), lambda = rep(NA_real_, n),
    components = rep(NA_integer_, n)
  )
  grids <- list()
  if ("ridge" %in% models) {
    lambda <- sort(compare_positive_values(spec$ridge_lambda, "ridge_lambda"), decreasing = TRUE)
    grid <- empty("ridge", length(lambda))
    grid$alpha <- 0
    grid$lambda <- lambda
    grids$ridge <- grid
  }
  if ("elastic_net" %in% models) {
    alpha <- compare_positive_values(spec$elastic_net_alpha, "elastic_net_alpha", upper = 1)
    lambda <- compare_positive_values(spec$elastic_net_lambda, "elastic_net_lambda")
    combos <- expand.grid(alpha = alpha, lambda = lambda)
    combos <- combos[order(-combos$lambda, -combos$alpha), ]
    grid <- empty("elastic_net", nrow(combos))
    grid$alpha <- combos$alpha
    grid$lambda <- combos$lambda
    grids$elastic_net <- grid
  }
  if ("pca_lda" %in% models) {
    components <- spec$pca_components
    if (!is.numeric(components) || !length(components) || any(!is.finite(components)) ||
        any(components < 1) || any(components != floor(components)) ||
        any(components > n_predictors)) {
      stop("Set pca_components to whole numbers from 1 to the number of predictors (",
           n_predictors, ").")
    }
    components <- sort(unique(as.integer(components)))
    grid <- empty("pca_lda", length(components))
    grid$components <- components
    grids$pca_lda <- grid
  }
  lapply(grids, function(grid) {
    grid$candidate <- ifelse(
      grid$model == "pca_lda", sprintf("components=%d", grid$components),
      ifelse(grid$model == "ridge", sprintf("lambda=%g", grid$lambda),
             sprintf("alpha=%g, lambda=%g", grid$alpha, grid$lambda))
    )
    grid
  })
}

# spec: analysis list. grids: output of compare_grids().
# Returns a named list (one entry per overridden model) holding the row of the
# model's grid that is forced and the stated reason. NULL overrides give list().
compare_overrides <- function(spec, grids) {
  overrides <- spec$overrides
  if (is.null(overrides) || !length(overrides)) return(list())
  if (!is.list(overrides) || is.null(names(overrides)) || !all(names(overrides) %in% names(grids))) {
    stop("Name each override after a selected model: ", paste(names(grids), collapse = ", "), ".")
  }
  parameters <- list(ridge = "lambda", elastic_net = c("alpha", "lambda"), pca_lda = "components")
  lapply(setNames(names(overrides), names(overrides)), function(model) {
    entry <- overrides[[model]]
    reason <- entry$reason
    if (!is.character(reason) || length(reason) != 1L || !nzchar(trimws(reason))) {
      stop("Give the ", model, " override a reason.")
    }
    if (!setequal(setdiff(names(entry), "reason"), parameters[[model]])) {
      stop("Set the ", model, " override to ", paste(parameters[[model]], collapse = " and "),
           " plus a reason.")
    }
    grid <- grids[[model]]
    matches <- rep(TRUE, nrow(grid))
    for (parameter in parameters[[model]]) {
      value <- entry[[parameter]]
      if (length(value) != 1L || !is.numeric(value)) stop("Override values must be single numbers.")
      matches <- matches & abs(grid[[parameter]] - value) < 1e-12
    }
    if (sum(matches) != 1L) stop("The ", model, " override must equal one setting in its grid.")
    list(row = which(matches), reason = reason)
  })
}

# ---- Read data and build folds ----

# path: CSV path. spec: analysis list (id, outcome, positive, predictors, optional site).
# Returns list(id, y, x, site) with one row per subject; site is NULL when unused.
# Duplicate or missing IDs are rejected by read_ridge_data().
read_compare_data <- function(path, spec) {
  input <- read_ridge_data(path, spec)
  site <- NULL
  if (!is.null(spec$site)) {
    if (!is.character(spec$site) || length(spec$site) != 1L ||
        spec$site %in% c(spec$id, spec$outcome, spec$predictors)) {
      stop("Set site to NULL or one column that is not an ID, outcome, or predictor.")
    }
    raw <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                           progress = FALSE)
    if (!spec$site %in% names(raw)) stop("Missing site column: ", spec$site)
    site <- raw[[spec$site]]
    if (anyNA(site) || any(!nzchar(site))) stop("Every subject needs a site value.")
  }
  c(input, list(site = site))
}

# strata: character vector with one stratum per row. k: number of folds.
# seed: one integer. Returns integer fold labels 1..k. Each stratum is shuffled
# and dealt across folds; the dealing continues between strata so sizes stay balanced.
stratified_folds <- function(strata, k, seed) {
  with_fixed_seed(seed, {
    fold <- integer(length(strata))
    offset <- 0L
    for (stratum in sort(unique(strata))) {
      rows <- which(strata == stratum)
      rows <- rows[sample.int(length(rows))]
      fold[rows] <- (offset + seq_along(rows) - 1L) %% k + 1L
      offset <- offset + length(rows)
    }
    fold
  })
}

# strata: character vector. fraction: proportion held out (0 for none). seed: integer.
# Returns a logical vector marking holdout rows, at least one per stratum.
compare_holdout <- function(strata, fraction, seed) {
  holdout <- logical(length(strata))
  if (fraction == 0) return(holdout)
  with_fixed_seed(seed, {
    for (stratum in sort(unique(strata))) {
      rows <- which(strata == stratum)
      count <- max(1L, floor(length(rows) * fraction))
      holdout[rows[sample.int(length(rows), count)]] <- TRUE
    }
  })
  holdout
}

# counts: named integer vector of development subjects per stratum.
# Stops with a message naming the strata that cannot support the folds.
# Needs every stratum in every outer fold and enough training subjects per inner fold.
compare_check_feasible <- function(counts, outer_folds, inner_folds, stratified_by) {
  feasible <- counts >= outer_folds & counts - ceiling(counts / outer_folds) >= inner_folds
  if (all(feasible)) return(invisible(TRUE))
  needed <- outer_folds
  while (needed - ceiling(needed / outer_folds) < inner_folds) needed <- needed + 1L
  bad <- names(counts)[!feasible]
  stop(sprintf(
    paste("The folds are infeasible: stratifying by %s with %d outer and %d inner folds needs at",
          "least %d development subjects per stratum, but found %s. Reduce outer_folds or",
          "inner_folds, lower holdout, or drop site."),
    stratified_by, outer_folds, inner_folds, needed,
    paste(sprintf("%s (%d)", bad, counts[bad]), collapse = ", ")
  ), call. = FALSE)
}

# ---- Fit and predict candidates ----

# x_train, x_new: numeric matrices. y_train: 0/1 vector. alpha: glmnet mixing value.
# lambda: descending penalties. Returns positive-class probabilities, rows of
# x_new by columns of lambda. glmnet standardizes with the rows of x_train only.
compare_glmnet <- function(x_train, y_train, alpha, lambda, x_new) {
  fit <- glmnet::glmnet(x_train, y_train, family = "binomial", alpha = alpha, lambda = lambda)
  if (length(fit$lambda) == length(lambda)) {
    return(predict(fit, x_new, s = lambda, type = "response"))
  }
  # glmnet may stop a path early; fit each penalty on its own instead.
  sapply(lambda, function(value) {
    single <- glmnet::glmnet(x_train, y_train, family = "binomial", alpha = alpha,
                             lambda = c(value, value * 0.999))
    as.numeric(predict(single, x_new, s = value, type = "response"))
  })
}

# grid: PCA candidates (components). x_train, x_new: numeric matrices. y_train: 0/1.
# Centers, scales, and rotates using x_train only, then fits LDA on the scores.
# Stops if a requested component count exceeds the rank of x_train.
compare_pca_lda <- function(grid, x_train, y_train, x_new) {
  spread <- apply(x_train, 2, stats::sd)
  if (any(!is.finite(spread) | spread <= 0)) {
    stop("PCA needs every predictor to vary within the rows used to fit it.", call. = FALSE)
  }
  pca <- stats::prcomp(x_train, center = TRUE, scale. = TRUE)
  rank <- sum(pca$sdev > pca$sdev[1] * 1e-8)
  if (max(grid$components) > rank) {
    stop(sprintf(paste("pca_components includes %d, but the %d rows used to fit PCA have rank %d.",
                       "Use at most %d components."),
                 max(grid$components), nrow(x_train), rank, rank), call. = FALSE)
  }
  scores_train <- pca$x
  scores_new <- predict(pca, x_new)
  grouping <- factor(y_train, levels = c(0L, 1L))
  vapply(seq_len(nrow(grid)), function(row) {
    keep <- seq_len(grid$components[row])
    fit <- MASS::lda(scores_train[, keep, drop = FALSE], grouping = grouping)
    predict(fit, scores_new[, keep, drop = FALSE])$posterior[, "1"]
  }, numeric(nrow(x_new)))
}

# model: "ridge", "elastic_net", or "pca_lda". grid: that model's candidates.
# Returns probabilities for x_new: one column per candidate, in grid order.
compare_predict <- function(model, grid, x_train, y_train, x_new) {
  if (model == "pca_lda") return(compare_pca_lda(grid, x_train, y_train, x_new))
  probability <- matrix(NA_real_, nrow(x_new), nrow(grid))
  for (alpha in unique(grid$alpha)) {
    columns <- which(grid$alpha == alpha)
    columns <- columns[order(grid$lambda[columns], decreasing = TRUE)]
    probability[, columns] <- compare_glmnet(x_train, y_train, alpha, grid$lambda[columns], x_new)
  }
  probability
}

# ---- Tune candidates on inner folds ----

# x, y: rows of one training set. inner: inner fold labels for those rows.
# Returns one row per candidate and inner fold with ROC AUC and log loss.
compare_inner_scores <- function(model, grid, x, y, inner) {
  rows <- lapply(sort(unique(inner)), function(fold) {
    validate <- inner == fold
    probability <- compare_predict(model, grid, x[!validate, , drop = FALSE], y[!validate],
                                   x[validate, , drop = FALSE])
    data.frame(
      inner_fold = fold, candidate = grid$candidate,
      roc_auc = apply(probability, 2, function(p) ridge_score(y[validate], p, "roc_auc")),
      log_loss = apply(probability, 2, function(p) ridge_score(y[validate], p, "log_loss")),
      row.names = NULL
    )
  })
  do.call(rbind, rows)
}

# scores: output of compare_inner_scores(). grid: candidates in tie-break order.
# metric: "roc_auc" or "log_loss". selection: "best_mean" or "most_fold_wins".
# Returns the grid with mean, SD, fold wins, rank (1 = recommended), and a flag.
# A fold win is the best score in that fold; scores within 1e-12 tie and go to the
# simpler candidate. Ranking ties fall back to the other criterion, then the
# simpler candidate (larger lambda, larger alpha, fewer components).
compare_rank <- function(scores, grid, metric, selection) {
  direction <- if (metric == "log_loss") -1 else 1
  by_fold <- sapply(grid$candidate, function(name) {
    directed <- direction * scores[[metric]][scores$candidate == name]
    directed[order(scores$inner_fold[scores$candidate == name])]
  })
  by_fold <- matrix(by_fold, ncol = nrow(grid))
  winner <- apply(by_fold, 1, function(row) which(row >= max(row) - 1e-12)[1L])
  wins <- tabulate(winner, nbins = nrow(grid))
  mean_score <- direction * colMeans(by_fold)
  directed_mean <- round(direction * mean_score, 12)
  ranking <- if (selection == "most_fold_wins") {
    order(-wins, -directed_mean, seq_len(nrow(grid)))
  } else {
    order(-directed_mean, -wins, seq_len(nrow(grid)))
  }
  grid$mean_score <- mean_score
  grid$sd_score <- apply(by_fold, 2, stats::sd)
  grid$fold_wins <- wins
  grid$rank <- match(seq_len(nrow(grid)), ranking)
  grid$recommended <- grid$rank == 1L
  grid
}

# ---- Run the comparison ----

# path: CSV path. spec: analysis list from 00_run.R.
# Returns the same fields as other workflows: tables, plot, annotation, methods.
run_classification_compare <- function(path, spec) {
  if (!spec$metric %in% c("roc_auc", "log_loss")) stop("Choose roc_auc or log_loss.")
  if (!spec$selection %in% c("best_mean", "most_fold_wins")) {
    stop("Choose best_mean or most_fold_wins.")
  }
  whole <- function(value) length(value) == 1L && is.numeric(value) && is.finite(value) &&
    value == floor(value)
  if (!whole(spec$outer_folds) || spec$outer_folds < 2L || !whole(spec$inner_folds) ||
      spec$inner_folds < 2L) {
    stop("Set outer_folds and inner_folds to whole numbers of at least two.")
  }
  holdout_fraction <- if (is.null(spec$holdout)) 0 else spec$holdout
  if (length(holdout_fraction) != 1L || !is.numeric(holdout_fraction) ||
      !is.finite(holdout_fraction) || holdout_fraction < 0 || holdout_fraction >= 1) {
    stop("Set holdout to 0 (none) or a proportion between zero and one.")
  }
  if (!whole(spec$seed)) stop("Set seed to one whole number.")
  outer_folds <- as.integer(spec$outer_folds)
  inner_folds <- as.integer(spec$inner_folds)

  input <- read_compare_data(path, spec)
  grids <- compare_grids(spec, ncol(input$x))
  models <- names(grids)
  overrides <- compare_overrides(spec, grids)
  reason_for <- function(model) if (is.null(overrides[[model]])) "" else overrides[[model]]$reason

  # Strata: outcome, or site by outcome.
  strata <- as.character(input$y)
  stratified_by <- "outcome"
  if (!is.null(input$site)) {
    strata <- paste(input$site, input$y, sep = " | outcome ")
    stratified_by <- "site by outcome"
  }
  holdout <- compare_holdout(strata, holdout_fraction, spec$seed)
  development <- which(!holdout)
  counts <- table(factor(strata[development], levels = sort(unique(strata))))
  compare_check_feasible(setNames(as.integer(counts), names(counts)), outer_folds, inner_folds,
                         stratified_by)

  outer <- integer(length(strata))
  outer[development] <- stratified_folds(strata[development], outer_folds, spec$seed + 1L)
  subject <- function(rows) input$id[rows]

  inner_tables <- score_tables <- summary_tables <- selected_tables <- list()
  prediction_tables <- list()
  for (split in seq_len(outer_folds)) {
    training <- which(outer != 0L & outer != split)
    assessment <- which(outer == split)
    # One set of inner folds per split, shared by every model and candidate.
    inner <- stratified_folds(strata[training], inner_folds, spec$seed + 1L + split)
    inner_tables[[split]] <- data.frame(outer_fold = split, subject_id = subject(training),
                                        inner_fold = inner)
    for (model in models) {
      grid <- grids[[model]]
      scores <- compare_inner_scores(model, grid, input$x[training, , drop = FALSE],
                                     input$y[training], inner)
      ranked <- compare_rank(scores, grid, spec$metric, spec$selection)
      recommended <- which(ranked$recommended)
      used <- if (is.null(overrides[[model]])) recommended else overrides[[model]]$row
      # Refit on the full outer training set; predict the assessment rows.
      probability <- compare_predict(model, grid, input$x[training, , drop = FALSE],
                                     input$y[training], input$x[assessment, , drop = FALSE])
      key <- data.frame(outer_fold = split, model = model)
      score_tables[[length(score_tables) + 1L]] <- cbind(key, scores)
      summary_tables[[length(summary_tables) + 1L]] <- cbind(
        key, ranked[c("candidate", "alpha", "lambda", "components", "mean_score", "sd_score",
                      "fold_wins", "rank", "recommended")])
      selected_tables[[length(selected_tables) + 1L]] <- data.frame(
        outer_fold = split, model = model, metric = spec$metric, rule = spec$selection,
        recommended_setting = grid$candidate[recommended], used_setting = grid$candidate[used],
        override = !is.null(overrides[[model]]), override_reason = reason_for(model),
        used_alpha = grid$alpha[used], used_lambda = grid$lambda[used],
        used_components = grid$components[used]
      )
      prediction_tables[[length(prediction_tables) + 1L]] <- data.frame(
        subject_id = subject(assessment), outer_fold = split, model = model,
        observed = input$y[assessment], probability = probability[, used],
        used_setting = grid$candidate[used]
      )
    }
  }
  bind <- function(parts) do.call(rbind, c(parts, list(make.row.names = FALSE)))
  predictions <- bind(prediction_tables)
  outer_scores <- bind(lapply(split(predictions, list(predictions$outer_fold, predictions$model),
                                    drop = TRUE), function(part) {
    data.frame(outer_fold = part$outer_fold[1], model = part$model[1], n_assessed = nrow(part),
               n_positive = sum(part$observed),
               roc_auc = ridge_score(part$observed, part$probability, "roc_auc"),
               log_loss = ridge_score(part$observed, part$probability, "log_loss"))
  }))
  outer_scores <- outer_scores[order(match(outer_scores$model, models), outer_scores$outer_fold), ]
  row.names(outer_scores) <- NULL
  comparison <- compare_models_table(outer_scores, models, spec$metric)
  differences <- compare_paired_differences(outer_scores, models, spec$metric)

  # Optional holdout: tune the chosen family on all development rows, refit, evaluate.
  holdout_tables <- NULL
  if (any(holdout)) {
    chosen <- comparison$model[comparison$rank_by_mean == 1L]
    grid <- grids[[chosen]]
    inner <- stratified_folds(strata[development], inner_folds, spec$seed + 2L + outer_folds)
    scores <- compare_inner_scores(chosen, grid, input$x[development, , drop = FALSE],
                                   input$y[development], inner)
    ranked <- compare_rank(scores, grid, spec$metric, spec$selection)
    recommended <- which(ranked$recommended)
    used <- if (is.null(overrides[[chosen]])) recommended else overrides[[chosen]]$row
    test <- which(holdout)
    probability <- compare_predict(chosen, grid, input$x[development, , drop = FALSE],
                                   input$y[development], input$x[test, , drop = FALSE])[, used]
    holdout_tables <- list(
      holdout_tuning_folds = data.frame(subject_id = subject(development), inner_fold = inner),
      holdout_candidate_scores = cbind(model = chosen, scores),
      holdout_candidates = cbind(model = chosen, ranked[c("candidate", "alpha", "lambda",
        "components", "mean_score", "sd_score", "fold_wins", "rank", "recommended")]),
      holdout_predictions = data.frame(subject_id = subject(test), model = chosen,
                                       observed = input$y[test], probability = probability,
                                       used_setting = grid$candidate[used]),
      holdout_metrics = data.frame(
        model = chosen, recommended_setting = grid$candidate[recommended],
        used_setting = grid$candidate[used], override = !is.null(overrides[[chosen]]),
        override_reason = reason_for(chosen),
        n_holdout = length(test), n_positive = sum(input$y[test]),
        roc_auc = ridge_score(input$y[test], probability, "roc_auc"),
        log_loss = ridge_score(input$y[test], probability, "log_loss")
      )
    )
  }

  role <- ifelse(holdout, "holdout", "outer_assessment")
  fold_assignments <- data.frame(subject_id = input$id, outcome = input$y, role = role,
                                 outer_fold = outer)
  if (!is.null(input$site)) fold_assignments$site <- input$site
  metric_data <- data.frame(
    quantity = c("inner_validation_score", "outer_assessment_score",
                 if (any(holdout)) "holdout_score"),
    rows = c("Inner validation folds inside each outer training set",
             "Outer assessment fold of each split (same subjects for every model)",
             if (any(holdout)) "Holdout subjects set aside before any fitting"),
    used_for_tuning = c(TRUE, FALSE, if (any(holdout)) FALSE),
    used_for_model_family_comparison = c(FALSE, TRUE, if (any(holdout)) FALSE)
  )
  tables <- c(
    list(
      model_comparison = comparison, paired_differences = differences,
      outer_scores = outer_scores, selected_settings = bind(selected_tables),
      candidate_summary = bind(summary_tables), candidate_scores = bind(score_tables),
      outer_predictions = predictions, outer_folds = fold_assignments,
      inner_folds = bind(inner_tables), metric_data = metric_data
    ),
    holdout_tables
  )

  caption <- paste("Outer assessment scores are model-comparison evidence. If a model family",
                   "is chosen from them, the best score is not an independent evaluation.")
  list(
    tables = tables,
    plot = compare_plot(outer_scores, models, spec$metric, caption),
    annotation = caption,
    summary_only = c("outer_folds", "inner_folds", "candidate_scores", "outer_predictions",
                     "holdout_predictions", "holdout_tuning_folds", "holdout_candidate_scores"),
    methods = compare_methods(spec, input, grids, overrides, outer, holdout, stratified_by,
                              comparison, tables$holdout_metrics)
  )
}

# ---- Summaries, figure, and methods text ----

# outer_scores: one row per outer fold and model. models: model names. metric: string.
# Returns one row per model: mean, SD, range of the selection metric across outer
# folds, the other metric's mean, rank by mean (1 = best), and outer folds won.
compare_models_table <- function(outer_scores, models, metric) {
  direction <- if (metric == "log_loss") -1 else 1
  other <- setdiff(c("roc_auc", "log_loss"), metric)
  rows <- lapply(models, function(model) {
    part <- outer_scores[outer_scores$model == model, ]
    data.frame(model = model, metric = metric, n_outer_folds = nrow(part),
               mean_outer_score = mean(part[[metric]]), sd_outer_score = stats::sd(part[[metric]]),
               min_outer_score = min(part[[metric]]), max_outer_score = max(part[[metric]]),
               other_metric = other, other_metric_mean = mean(part[[other]]))
  })
  table <- do.call(rbind, rows)
  table$rank_by_mean <- rank(-direction * round(table$mean_outer_score, 12), ties.method = "first")
  wide <- sapply(models, function(model) {
    part <- outer_scores[outer_scores$model == model, ]
    direction * part[[metric]][order(part$outer_fold)]
  })
  best <- apply(wide, 1, function(row) which(row >= max(row) - 1e-12))
  table$outer_folds_won <- tabulate(unlist(best), nbins = length(models))
  table$evidence <- "Model-comparison evidence; not an independent evaluation if used to choose a model."
  table
}

# Returns one row per model pair: the mean and SD of paired outer-fold differences
# (first minus second) in the selection metric, and folds where the first is better.
compare_paired_differences <- function(outer_scores, models, metric) {
  direction <- if (metric == "log_loss") -1 else 1
  rows <- list()
  for (first in seq_along(models)[-length(models)]) {
    for (second in (first + 1L):length(models)) {
      a <- outer_scores[outer_scores$model == models[first], ]
      b <- outer_scores[outer_scores$model == models[second], ]
      difference <- a[[metric]][order(a$outer_fold)] - b[[metric]][order(b$outer_fold)]
      rows[[length(rows) + 1L]] <- data.frame(
        model_1 = models[first], model_2 = models[second], metric = metric,
        n_outer_folds = length(difference), mean_difference = mean(difference),
        sd_difference = stats::sd(difference),
        folds_model_1_better = sum(direction * difference > 1e-12)
      )
    }
  }
  do.call(rbind, rows)
}

# Returns a ggplot of each outer fold's score for every model, joined by fold.
compare_plot <- function(outer_scores, models, metric, caption) {
  outer_scores$model <- factor(outer_scores$model, levels = models)
  label <- c(roc_auc = "Outer assessment ROC AUC", log_loss = "Outer assessment log loss")[[metric]]
  ggplot2::ggplot(outer_scores, ggplot2::aes(model, .data[[metric]])) +
    ggplot2::geom_line(ggplot2::aes(group = outer_fold), color = "grey60") +
    ggplot2::geom_point(size = 2) +
    ggplot2::stat_summary(fun = mean, geom = "point", shape = 18, size = 5, color = "firebrick") +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(x = NULL, y = label,
                  caption = paste0("Lines join the same outer fold; diamonds are means.\n",
                                   paste(strwrap(caption, 80), collapse = "\n"))) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
}

# Returns the methods draft as paragraphs separated by blank lines.
compare_methods <- function(spec, input, grids, overrides, outer, holdout, stratified_by,
                            comparison, holdout_metrics) {
  direction <- if (spec$metric == "log_loss") "smaller" else "larger"
  metric_name <- c(roc_auc = "ROC AUC", log_loss = "log loss")[[spec$metric]]
  rule <- c(best_mean = "best mean inner-fold score",
            most_fold_wins = "most inner-fold wins (ties broken by mean score)")[[spec$selection]]
  grid_text <- vapply(names(grids), function(model) {
    paste0(model, ": ", paste(grids[[model]]$candidate, collapse = "; "))
  }, character(1))
  design <- sprintf(paste(
    "Models (%s) predicted %s (positive level: %s) from %d numeric predictors for %d subjects",
    "(one row per subject). Subjects were split with nested cross-validation stratified by %s:",
    "%d outer folds and, within each outer training set, %d inner folds (seed %d).",
    "Every model was assessed on the same outer assessment subjects, and every candidate setting",
    "was scored on the same inner folds."),
    paste(names(grids), collapse = ", "), spec$outcome, spec$positive, ncol(input$x),
    length(input$y), stratified_by, spec$outer_folds, spec$inner_folds, spec$seed)
  preprocessing <- paste(
    "Predictors were standardized (ridge and elastic-net, by glmnet) or centered, scaled and",
    "rotated by principal components (PCA + LDA, by prcomp) using only the rows used to fit each",
    "model; the resulting transformation was then applied to the validation or assessment rows.",
    "PCA + LDA fitted linear discriminant analysis on the leading components with class priors",
    "from the fitting rows.",
    paste0("Candidate grids were ", paste(grid_text, collapse = ". "), "."))

  selection <- sprintf(paste(
    "Within each outer training set, settings were chosen using inner-fold %s only, selecting by",
    "%s (%s values are better). Each candidate's mean, SD and win count were recorded.",
    "Remaining ties went to the simpler setting (larger lambda, then larger alpha, then fewer",
    "components). The chosen setting was refit on the full outer training set and used to",
    "predict the outer assessment rows. Outer assessment scores never influenced tuning."),
    metric_name, rule, direction)
  override_text <- "No settings were overridden."
  if (length(overrides)) {
    override_text <- paste("Predeclared overrides replaced the automatic choice in every split:",
      paste(vapply(names(overrides), function(model) {
        sprintf("%s used %s (%s)", model, grids[[model]]$candidate[overrides[[model]]$row],
                overrides[[model]]$reason)
      }, character(1)), collapse = "; "),
      ". The automatic recommendation was recorded beside the setting used.")
  }
  evidence <- sprintf(paste(
    "Outer assessment %s (mean across %d outer folds) is reported for each model as",
    "model-comparison evidence: %s had the best mean. Because this comparison can be used to",
    "choose a model family, the best outer score is not an independent evaluation of that",
    "chosen model."),
    metric_name, spec$outer_folds, comparison$model[comparison$rank_by_mean == 1L])
  holdout_text <- "No separate holdout was used."
  if (!is.null(holdout_metrics)) {
    holdout_text <- sprintf(paste(
      "A separate holdout of %d subjects was set aside before any fitting and was not used for",
      "tuning or model-family selection. The family chosen from outer scores (%s) was tuned by",
      "inner folds on all development subjects, refit, and evaluated once on the holdout",
      "(ROC AUC %.3f, log loss %.3f)."),
      holdout_metrics$n_holdout, holdout_metrics$model, holdout_metrics$roc_auc,
      holdout_metrics$log_loss)
  }
  notes <- if (is.null(spec$notes)) "" else spec$notes
  paragraphs <- c(design, preprocessing, selection, override_text, evidence, holdout_text, notes)
  paste(paragraphs[nzchar(paragraphs)], collapse = "\n\n")
}
