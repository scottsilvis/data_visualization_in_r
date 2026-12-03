# classification_compare.R
# Purpose: Compare ridge, elastic-net, PCA + LDA, decision tree, random forest,
#   boosted tree, and neural-network classifiers with nested, stratified cross-validation.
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
#   Preprocessing: scaling (glmnet, nnet) and PCA (prcomp) are fitted on the fitting
#     rows of each split and then applied to the validation or assessment rows.
#   Optional holdout: rows set aside first, never used for tuning or model choice.
#   Probabilities: every model returns the probability of the declared positive class
#     (coded 1), checked to be finite and within [0, 1].
#   Failed fits: an unconverged neural network is recorded and cannot win tuning.

# Every available model, and the models used when `models` is not set.
compare_models <- c("ridge", "elastic_net", "pca_lda", "decision_tree", "random_forest",
                    "boosted_tree", "neural_network")
compare_default_models <- c("ridge", "elastic_net", "pca_lda")

# Tuning parameters of each model, and the columns that hold them in candidate tables.
compare_parameters <- list(
  ridge = "lambda", elastic_net = c("alpha", "lambda"), pca_lda = "components",
  decision_tree = c("cp", "maxdepth"), random_forest = "mtry",
  boosted_tree = c("max_depth", "learning_rate", "nrounds"),
  neural_network = c("hidden_units", "decay")
)
compare_parameter_columns <- c("alpha", "lambda", "components", "cp", "maxdepth", "mtry",
                               "max_depth", "learning_rate", "nrounds", "hidden_units", "decay")
compare_summary_columns <- c("candidate", compare_parameter_columns, "mean_score", "sd_score",
                             "fold_wins", "inner_failures", "rank", "recommended")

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

# values: numeric vector. label: setting name for messages. lower, upper: allowed range.
# Returns the sorted unique whole numbers after checking they are finite and in range.
compare_whole_values <- function(values, label, lower = 1, upper = Inf) {
  if (!is.numeric(values) || !length(values) || any(!is.finite(values)) ||
      any(values != floor(values)) || any(values < lower) || any(values > upper)) {
    stop("Set ", label, " to whole numbers from ", lower,
         if (is.finite(upper)) paste0(" to ", upper), ".")
  }
  sort(unique(as.integer(values)))
}

# spec: analysis list from 00_run.R. n_predictors: number of predictor columns.
# Returns a named list with one candidate data frame per selected model. Candidates
# are ordered from simplest to most flexible (the tie-break order):
#   ridge: larger lambda. elastic_net: larger lambda, then larger alpha.
#   pca_lda: fewer components. decision_tree: larger cp, then smaller maxdepth.
#   random_forest: smaller mtry. boosted_tree: smaller max_depth, then fewer rounds,
#   then smaller learning rate. neural_network: fewer hidden units, then larger decay.
# Settings left NULL use the defaults documented in docs/classification_compare.md.
compare_grids <- function(spec, n_predictors) {
  models <- spec$models
  if (is.null(models)) models <- compare_default_models
  if (!is.character(models) || length(models) < 2L || anyDuplicated(models) ||
      !all(models %in% compare_models)) {
    stop("Set models to at least two of: ", paste(compare_models, collapse = ", "), ".")
  }
  # combos: parameter columns already in tie-break order. Returns a full candidate table.
  candidates <- function(model, combos) {
    grid <- data.frame(model = rep(model, nrow(combos)))
    for (column in compare_parameter_columns) {
      grid[[column]] <- if (column %in% names(combos)) combos[[column]] else NA_real_
    }
    grid$candidate <- compare_label(model, grid)
    grid
  }
  grids <- list()
  if ("ridge" %in% models) {
    lambda <- sort(compare_positive_values(spec$ridge_lambda, "ridge_lambda"), decreasing = TRUE)
    grids$ridge <- candidates("ridge", data.frame(alpha = 0, lambda = lambda))
  }
  if ("elastic_net" %in% models) {
    alpha <- compare_positive_values(spec$elastic_net_alpha, "elastic_net_alpha", upper = 1)
    lambda <- compare_positive_values(spec$elastic_net_lambda, "elastic_net_lambda")
    combos <- expand.grid(alpha = alpha, lambda = lambda)
    grids$elastic_net <- candidates("elastic_net", combos[order(-combos$lambda, -combos$alpha), ])
  }
  if ("pca_lda" %in% models) {
    components <- spec$pca_components
    if (!is.numeric(components) || !length(components) || any(!is.finite(components)) ||
        any(components < 1) || any(components != floor(components)) ||
        any(components > n_predictors)) {
      stop("Set pca_components to whole numbers from 1 to the number of predictors (",
           n_predictors, ").")
    }
    grids$pca_lda <- candidates("pca_lda", data.frame(components = sort(unique(as.integer(components)))))
  }
  if ("decision_tree" %in% models) {
    cp <- compare_positive_values(spec$tree_cp %||% c(0.05, 0.01), "tree_cp", upper = 1)
    maxdepth <- compare_whole_values(spec$tree_maxdepth %||% c(2, 4), "tree_maxdepth", 1, 30)
    combos <- expand.grid(cp = cp, maxdepth = maxdepth)
    grids$decision_tree <- candidates("decision_tree", combos[order(-combos$cp, combos$maxdepth), ])
  }
  if ("random_forest" %in% models) {
    mtry <- compare_whole_values(spec$forest_mtry %||% unique(pmax(1, c(floor(sqrt(n_predictors)), n_predictors))),
                                 "forest_mtry", 1, n_predictors)
    grids$random_forest <- candidates("random_forest", data.frame(mtry = mtry))
  }
  if ("boosted_tree" %in% models) {
    combos <- expand.grid(
      max_depth = compare_whole_values(spec$boost_max_depth %||% c(2, 3), "boost_max_depth", 1, 20),
      nrounds = compare_whole_values(spec$boost_nrounds %||% c(25, 50), "boost_nrounds", 1),
      learning_rate = compare_positive_values(spec$boost_learning_rate %||% c(0.1, 0.3),
                                              "boost_learning_rate", upper = 1)
    )
    combos <- combos[order(combos$max_depth, combos$nrounds, combos$learning_rate), ]
    grids$boosted_tree <- candidates("boosted_tree", combos)
  }
  if ("neural_network" %in% models) {
    combos <- expand.grid(
      hidden_units = compare_whole_values(spec$nn_hidden_units %||% c(2, 4), "nn_hidden_units", 1, 50),
      decay = compare_positive_values(spec$nn_decay %||% c(0.1, 0.01), "nn_decay")
    )
    grids$neural_network <- candidates("neural_network",
                                       combos[order(combos$hidden_units, -combos$decay), ])
  }
  lapply(grids[models[models %in% names(grids)]], function(grid) {
    row.names(grid) <- NULL
    grid
  })
}

# model: model name. grid: candidate table with parameter columns. Returns one label per row.
compare_label <- function(model, grid) {
  switch(model,
    ridge = sprintf("lambda=%g", grid$lambda),
    elastic_net = sprintf("alpha=%g, lambda=%g", grid$alpha, grid$lambda),
    pca_lda = sprintf("components=%d", as.integer(grid$components)),
    decision_tree = sprintf("cp=%g, maxdepth=%d", grid$cp, as.integer(grid$maxdepth)),
    random_forest = sprintf("mtry=%d", as.integer(grid$mtry)),
    boosted_tree = sprintf("max_depth=%d, nrounds=%d, learning_rate=%g",
                           as.integer(grid$max_depth), as.integer(grid$nrounds), grid$learning_rate),
    neural_network = sprintf("hidden_units=%d, decay=%g", as.integer(grid$hidden_units), grid$decay)
  )
}

# spec: analysis list. Returns the fixed (untuned) settings shared by every candidate:
# one seed for forest, boosting, and network fits, plus tree count, thread count, and
# the neural network's iteration limit. Defaults are in docs/classification_compare.md.
compare_settings <- function(spec) {
  settings <- list(
    seed = as.integer(spec$seed),
    forest_trees = compare_whole_values(spec$forest_trees %||% 200L, "forest_trees")[1],
    threads = compare_whole_values(spec$threads %||% 1L, "threads")[1],
    nn_maxit = compare_whole_values(spec$nn_maxit %||% 500L, "nn_maxit")[1]
  )
  if (length(spec$forest_trees) > 1L || length(spec$threads) > 1L || length(spec$nn_maxit) > 1L) {
    stop("Set forest_trees, threads, and nn_maxit to single whole numbers.")
  }
  settings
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
  parameters <- compare_parameters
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

# grid: all candidates of one model. alpha, lambda: see compare_glmnet().
# Returns probabilities for x_new, one column per candidate in grid order.
compare_glmnet_candidates <- function(grid, x_train, y_train, x_new) {
  probability <- matrix(NA_real_, nrow(x_new), nrow(grid))
  for (alpha in unique(grid$alpha)) {
    columns <- which(grid$alpha == alpha)
    columns <- columns[order(grid$lambda[columns], decreasing = TRUE)]
    probability[, columns] <- compare_glmnet(x_train, y_train, alpha, grid$lambda[columns], x_new)
  }
  probability
}

# n: rows of new data. grid: candidates. fit_one: function of a grid row index that
# returns n positive-class probabilities. Returns an n by candidates matrix.
compare_columns <- function(n, grid, fit_one) {
  matrix(vapply(seq_len(nrow(grid)), fit_one, numeric(n)), nrow = n)
}

# Tree, forest, and boosting models need no scaling. Predictors are renamed x1, x2, ...
# so any CSV header is safe in a formula or data frame.
compare_frame <- function(x) {
  frame <- as.data.frame(x)
  names(frame) <- paste0("x", seq_len(ncol(x)))
  frame
}

# grid: decision-tree candidates (cp, maxdepth). Returns positive-class probabilities.
# A tree that prunes to its root node is a valid fit and predicts the training prevalence.
compare_tree <- function(grid, x_train, y_train, x_new) {
  train <- compare_frame(x_train)
  train$y <- factor(y_train, levels = c(0L, 1L))
  new <- compare_frame(x_new)
  compare_columns(nrow(x_new), grid, function(row) {
    control <- rpart::rpart.control(cp = grid$cp[row], maxdepth = grid$maxdepth[row], xval = 0)
    fit <- rpart::rpart(y ~ ., data = train, method = "class", control = control)
    unname(predict(fit, new, type = "prob")[, "1"])
  })
}

# grid: forest candidates (mtry). settings: from compare_settings(). Fits probability
# forests with a fixed seed and thread count, leaving the caller's random numbers alone.
compare_forest <- function(grid, x_train, y_train, x_new, settings) {
  train <- compare_frame(x_train)
  response <- factor(y_train, levels = c(0L, 1L))
  new <- compare_frame(x_new)
  compare_columns(nrow(x_new), grid, function(row) {
    with_fixed_seed(settings$seed, {
      fit <- ranger::ranger(
        x = train, y = response, num.trees = settings$forest_trees, mtry = grid$mtry[row],
        probability = TRUE, num.threads = settings$threads, seed = settings$seed
      )
      unname(predict(fit, new, num.threads = settings$threads, seed = settings$seed)$predictions[, "1"])
    })
  })
}

# grid: boosting candidates (max_depth, nrounds, learning_rate). Fits binary logistic
# boosting for exactly nrounds rounds. No validation data is used while fitting, so
# there is no early stopping and nothing outside the fitting rows informs the model.
compare_boost <- function(grid, x_train, y_train, x_new, settings) {
  train <- xgboost::xgb.DMatrix(x_train, label = y_train)
  new <- xgboost::xgb.DMatrix(x_new)
  compare_columns(nrow(x_new), grid, function(row) {
    params <- list(objective = "binary:logistic", max_depth = grid$max_depth[row],
                   eta = grid$learning_rate[row], nthread = settings$threads, seed = settings$seed)
    fit <- xgboost::xgb.train(params, train, nrounds = grid$nrounds[row], verbose = 0)
    predict(fit, new)
  })
}

# grid: network candidates (hidden_units, decay). Scales with the mean and SD of
# x_train, then fits one hidden layer with a logistic output for the positive class.
# A fit that stops at nn_maxit without converging gets NA probabilities and a
# "failure" attribute, so it can be recorded and can never win tuning.
compare_nnet <- function(grid, x_train, y_train, x_new, settings) {
  center <- colMeans(x_train)
  spread <- apply(x_train, 2, stats::sd)
  if (any(!is.finite(spread) | spread <= 0)) {
    stop("The neural network needs every predictor to vary within the rows used to fit it.",
         call. = FALSE)
  }
  scaled <- function(x) sweep(sweep(x, 2, center), 2, spread, "/")
  train <- scaled(x_train)
  new <- scaled(x_new)
  probability <- matrix(NA_real_, nrow(x_new), nrow(grid))
  failure <- character(nrow(grid))
  for (row in seq_len(nrow(grid))) {
    fit <- with_fixed_seed(settings$seed, nnet::nnet(
      train, y_train, size = grid$hidden_units[row], decay = grid$decay[row],
      maxit = settings$nn_maxit, entropy = TRUE, trace = FALSE
    ))
    if (fit$convergence != 0L) {
      failure[row] <- sprintf("did not converge within %d iterations", settings$nn_maxit)
    } else {
      probability[, row] <- as.numeric(predict(fit, new, type = "raw"))
    }
  }
  structure(probability, failure = failure)
}

# probability: candidate probabilities. rows, columns: expected dimensions.
# Stops unless every fitted candidate has finite probabilities in [0, 1]. Returns the
# probabilities as a plain matrix with a "failure" attribute ("" for fitted candidates).
compare_check_probability <- function(probability, model, rows, columns) {
  failure <- attr(probability, "failure")
  if (is.null(failure)) failure <- character(columns)
  probability <- matrix(as.numeric(probability), rows, columns)
  fitted <- probability[, !nzchar(failure), drop = FALSE]
  if (any(!is.finite(fitted) | fitted < 0 | fitted > 1)) {
    stop("The ", model, " model returned positive-class probabilities that are not finite and in [0, 1].",
         call. = FALSE)
  }
  structure(probability, failure = failure)
}

# model: a name in compare_models. grid: that model's candidates. settings: fixed settings.
# Returns validated probabilities of the positive class (coded 1) for x_new: one
# column per candidate, in grid order, with a "failure" attribute.
compare_predict <- function(model, grid, x_train, y_train, x_new,
                            settings = compare_settings(list(seed = 1L))) {
  probability <- switch(model,
    pca_lda = compare_pca_lda(grid, x_train, y_train, x_new),
    decision_tree = compare_tree(grid, x_train, y_train, x_new),
    random_forest = compare_forest(grid, x_train, y_train, x_new, settings),
    boosted_tree = compare_boost(grid, x_train, y_train, x_new, settings),
    neural_network = compare_nnet(grid, x_train, y_train, x_new, settings),
    compare_glmnet_candidates(grid, x_train, y_train, x_new)
  )
  compare_check_probability(probability, model, nrow(x_new), nrow(grid))
}

# ---- Tune candidates on inner folds ----

# x, y: rows of one training set. inner: inner fold labels for those rows.
# settings: from compare_settings(). Returns one row per candidate and inner fold with
# ROC AUC and log loss. A candidate whose fit failed has NA scores and a failure note.
#
# The inner out-of-fold probabilities (rows of x by candidates; each row is predicted by the
# fit that left its inner fold out) are attached as the "oof" attribute. Thresholds are
# learned from them, so no extra fits are needed.
compare_inner_scores <- function(model, grid, x, y, inner, settings = compare_settings(list(seed = 1L))) {
  oof <- matrix(NA_real_, length(y), nrow(grid))
  rows <- list()
  for (fold in sort(unique(inner))) {
    validate <- inner == fold
    probability <- compare_predict(model, grid, x[!validate, , drop = FALSE], y[!validate],
                                   x[validate, , drop = FALSE], settings)
    oof[validate, ] <- probability
    failure <- attr(probability, "failure")
    score <- function(metric) {
      ifelse(nzchar(failure), NA_real_,
             apply(probability, 2, function(p) ridge_score(y[validate], p, metric)))
    }
    rows[[length(rows) + 1L]] <- data.frame(
      inner_fold = fold, candidate = grid$candidate, roc_auc = score("roc_auc"),
      log_loss = score("log_loss"), failure = failure, row.names = NULL)
  }
  structure(do.call(rbind, rows), oof = oof)
}

# probability: output of compare_predict(). used: column index of the setting to use.
# where: text naming the split, for messages. Returns that setting's probabilities.
# Stops if the setting could not be fitted, so a failed fit is never used silently.
compare_used_probability <- function(probability, grid, used, where) {
  failure <- attr(probability, "failure")[used]
  if (nzchar(failure)) {
    stop(sprintf("The %s setting %s (%s) %s, so it cannot be used. Choose another setting or raise nn_maxit.",
                 grid$model[used], grid$candidate[used], where, failure), call. = FALSE)
  }
  probability[, used]
}

# scores: output of compare_inner_scores(). grid: candidates in tie-break order.
# metric: "roc_auc" or "log_loss". selection: "best_mean" or "most_fold_wins".
# Returns the grid with mean, SD, fold wins, rank (1 = recommended), and a flag.
# A fold win is the best score in that fold; scores within 1e-12 tie and go to the
# simpler candidate. Ranking ties fall back to the other criterion, then the
# simpler candidate: the grid order from compare_grids().
# A candidate with a failed fit in any inner fold is not scored: it has NA scores and
# rank, inner_failures counts its failed folds, and it cannot win folds or be
# recommended. Stops if no candidate was scored in every inner fold.
compare_rank <- function(scores, grid, metric, selection) {
  direction <- if (metric == "log_loss") -1 else 1
  by_fold <- sapply(grid$candidate, function(name) {
    directed <- direction * scores[[metric]][scores$candidate == name]
    directed[order(scores$inner_fold[scores$candidate == name])]
  })
  by_fold <- matrix(by_fold, ncol = nrow(grid))
  eligible <- which(colSums(is.na(by_fold)) == 0L)
  if (!length(eligible)) {
    notes <- unique(scores$failure[nzchar(scores$failure)])
    stop(sprintf("No %s setting could be scored in every inner fold%s.", grid$model[1],
                 if (length(notes)) paste0(" (", paste(notes, collapse = "; "), ")") else ""),
         call. = FALSE)
  }
  winner <- eligible[apply(by_fold[, eligible, drop = FALSE], 1,
                           function(row) which(row >= max(row) - 1e-12)[1L])]
  wins <- tabulate(winner, nbins = nrow(grid))
  mean_score <- direction * colMeans(by_fold)
  directed_mean <- round(direction * mean_score, 12)
  ranking <- if (selection == "most_fold_wins") {
    eligible[order(-wins[eligible], -directed_mean[eligible], eligible)]
  } else {
    eligible[order(-directed_mean[eligible], -wins[eligible], eligible)]
  }
  grid$mean_score <- mean_score
  grid$sd_score <- apply(by_fold, 2, stats::sd)
  grid$fold_wins <- wins
  grid$inner_failures <- as.integer(colSums(is.na(by_fold)))
  grid$rank <- match(seq_len(nrow(grid)), ranking)
  grid$recommended <- !is.na(grid$rank) & grid$rank == 1L
  grid
}

# ---- Probability metrics, calibration, and thresholds ----

# Average precision (AP), defined here as the step-wise area under the precision-recall curve:
#   AP = sum over distinct scores s, from high to low, of (recall(s) - recall(previous s)) * precision(s),
# where a subject is called positive when its score is >= s. Subjects that share a score enter
# together, so AP does not depend on the order of tied rows. AP is NA without positive subjects.
# y: 0/1 vector. p: probabilities. Returns one row per distinct score (high to low).
compare_pr_points <- function(y, p) {
  cut <- sort(unique(p), decreasing = TRUE)
  tp <- vapply(cut, function(t) sum(y == 1L & p >= t), numeric(1))
  fp <- vapply(cut, function(t) sum(y == 0L & p >= t), numeric(1))
  data.frame(threshold = cut, tp = tp, fp = fp, recall = tp / sum(y == 1L),
             precision = tp / (tp + fp))
}

compare_average_precision <- function(y, p) {
  if (!any(y == 1L)) return(NA_real_)
  points <- compare_pr_points(y, p)
  sum(diff(c(0, points$recall)) * points$precision)
}

# y: 0/1 vector. p: probabilities of the positive class. Returns one row: n, n_positive,
# prevalence (n_positive / n), ROC AUC (NA unless both classes occur), log loss, average
# precision, and the Brier score (mean squared difference between probability and outcome).
compare_probability_metrics <- function(y, p) {
  both <- any(y == 1L) && any(y == 0L)
  data.frame(
    n = length(y), n_positive = sum(y), prevalence = mean(y),
    roc_auc = if (both) ridge_score(y, p, "roc_auc") else NA_real_,
    log_loss = ridge_score(y, p, "log_loss"),
    average_precision = compare_average_precision(y, p),
    brier = mean((p - y)^2)
  )
}

# Mean and SD that stay missing, rather than NaN, when nothing is defined.
compare_mean <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
compare_sd <- function(x) if (sum(!is.na(x)) < 2L) NA_real_ else stats::sd(x, na.rm = TRUE)

# y, p: as above. bins: number of equal-width probability bins on [0, 1]. A bin is
# [lower, upper); the last bin also holds p = 1. Returns one row per bin, empty bins included.
compare_calibration_bins <- function(y, p, bins) {
  index <- pmin(floor(p * bins) + 1L, bins)
  do.call(rbind, lapply(seq_len(bins), function(bin) {
    keep <- index == bin
    data.frame(bin = bin, lower = (bin - 1) / bins, upper = bin / bins, n = sum(keep),
               n_positive = sum(y[keep]),
               mean_predicted = if (any(keep)) mean(p[keep]) else NA_real_,
               observed_rate = if (any(keep)) mean(y[keep]) else NA_real_)
  }))
}

# num, den: counts. Returns num / den, or NA when the denominator is zero.
compare_rate <- function(num, den) if (den > 0) num / den else NA_real_

# Rule for probabilities exactly equal to the threshold: a subject is called positive when
# probability >= threshold, so equality counts as positive. Returns one row of TP, FP, TN, FN,
# sensitivity, specificity, precision, and balanced accuracy; undefined rates are NA.
compare_confusion <- function(y, p, threshold) {
  call <- p >= threshold
  tp <- sum(call & y == 1L)
  fp <- sum(call & y == 0L)
  tn <- sum(!call & y == 0L)
  fn <- sum(!call & y == 1L)
  sensitivity <- compare_rate(tp, tp + fn)
  specificity <- compare_rate(tn, tn + fp)
  data.frame(TP = tp, FP = fp, TN = tn, FN = fn, sensitivity = sensitivity,
             specificity = specificity, precision = compare_rate(tp, tp + fp),
             balanced_accuracy = if (anyNA(c(sensitivity, specificity))) NA_real_ else
               (sensitivity + specificity) / 2)
}

# Rule "max_balanced_accuracy". y, p: the fitting data's inner out-of-fold outcomes and
# probabilities (nothing else is an input). Candidates are the distinct probabilities in p, each
# used as "positive when probability >= candidate". The candidate with the highest balanced
# accuracy wins. Ties (within 1e-12) go to the candidate closest to 0.5 (distance rounded to 12
# digits), and any remaining tie to the smaller candidate.
compare_choose_threshold <- function(y, p) {
  if (!any(y == 1L) || !any(y == 0L) || anyNA(p)) {
    stop("Learning a threshold needs finite inner predictions for both classes.", call. = FALSE)
  }
  candidates <- sort(unique(p))
  balanced <- vapply(candidates, function(t) compare_confusion(y, p, t)$balanced_accuracy,
                     numeric(1))
  best <- which(balanced >= max(balanced) - 1e-12)
  chosen <- best[order(round(abs(candidates[best] - 0.5), 12), candidates[best])[1L]]
  list(threshold = candidates[chosen], balanced_accuracy = balanced[chosen],
       n = length(y), n_positive = sum(y))
}

# spec: analysis list. Returns list(report, rule, fixed, bins).
#   report_thresholds: FALSE (default) or TRUE. threshold_rule: "fixed" (default) or
#   "max_balanced_accuracy". threshold: NULL (0.5) or a number in [0, 1]; used by "fixed" only.
#   calibration_bins: whole number of at least 2 (default 10).
compare_report_settings <- function(spec) {
  report <- spec$report_thresholds %||% FALSE
  rule <- spec$threshold_rule %||% "fixed"
  # [[ ]] avoids partial matching of threshold to threshold_rule.
  fixed <- spec[["threshold"]] %||% 0.5
  bins <- spec$calibration_bins %||% 10L
  if (!isTRUE(report) && !isFALSE(report)) stop("Set report_thresholds to TRUE or FALSE.")
  if (length(rule) != 1L || !rule %in% c("fixed", "max_balanced_accuracy")) {
    stop("Set threshold_rule to \"fixed\" or \"max_balanced_accuracy\".")
  }
  if (length(fixed) != 1L || !is.numeric(fixed) || !is.finite(fixed) || fixed < 0 || fixed > 1) {
    stop("Set threshold to NULL or a probability from 0 to 1.")
  }
  if (length(bins) != 1L || !is.numeric(bins) || !is.finite(bins) || bins != floor(bins) || bins < 2) {
    stop("Set calibration_bins to a whole number of at least 2.")
  }
  list(report = report, rule = rule, fixed = as.numeric(fixed), bins = as.integer(bins))
}

# One row for one model in one scope. The threshold comes from fit_y and fit_p alone (inner
# out-of-fold outcomes and probabilities of the used setting); new_y and new_p are only scored.
# scope: "outer_assessment" or "holdout". source: text naming the data behind fit_y and fit_p.
compare_threshold_row <- function(scope, outer_fold, model, setting, fit_y, fit_p, new_y, new_p,
                                  reporting, source) {
  if (reporting$rule == "fixed") {
    learned <- list(threshold = reporting$fixed, balanced_accuracy = NA_real_,
                    n = NA_integer_, n_positive = NA_integer_)
    source <- "none (fixed setting)"
  } else {
    learned <- compare_choose_threshold(fit_y, fit_p)
  }
  cbind(
    data.frame(scope = scope, outer_fold = outer_fold, model = model, used_setting = setting,
               threshold_rule = reporting$rule, threshold = learned$threshold,
               threshold_data = source, n_threshold_data = learned$n,
               n_threshold_positive = learned$n_positive,
               threshold_data_balanced_accuracy = learned$balanced_accuracy,
               n_scored = length(new_y)),
    compare_confusion(new_y, new_p, learned$threshold)
  )
}

# thresholds: outer-assessment rows from compare_threshold_row(). models: model names.
# Returns, per model and quantity, the mean and SD of the fold values (undefined folds are
# skipped and counted) beside the pooled out-of-fold value. Pooled counts are sums over folds
# and pooled rates come from those sums; with a learned rule each fold has its own threshold.
compare_threshold_summary <- function(thresholds, models) {
  quantities <- c("TP", "FP", "TN", "FN", "sensitivity", "specificity", "precision",
                  "balanced_accuracy")
  do.call(rbind, lapply(models, function(model) {
    part <- thresholds[thresholds$model == model, ]
    total <- colSums(part[c("TP", "FP", "TN", "FN")])
    pooled <- c(total, sensitivity = compare_rate(total[["TP"]], total[["TP"]] + total[["FN"]]),
                specificity = compare_rate(total[["TN"]], total[["TN"]] + total[["FP"]]),
                precision = compare_rate(total[["TP"]], total[["TP"]] + total[["FP"]]))
    pooled <- c(pooled, balanced_accuracy = mean(pooled[c("sensitivity", "specificity")]))
    data.frame(
      model = model, threshold_rule = part$threshold_rule[1], quantity = quantities,
      n_outer_folds = nrow(part),
      n_folds_defined = vapply(quantities, function(q) sum(!is.na(part[[q]])), integer(1)),
      mean_of_fold_values = vapply(quantities, function(q) compare_mean(part[[q]]), numeric(1)),
      sd_of_fold_values = vapply(quantities, function(q) compare_sd(part[[q]]), numeric(1)),
      pooled_out_of_fold = unname(pooled[quantities]),
      evidence = "Model-comparison evidence (outer assessment folds).", row.names = NULL
    )
  }))
}

# outer_scores: per-fold scores. predictions: pooled outer predictions. models: names.
# Returns per model and probability metric the mean of the fold scores and the value on all
# out-of-fold predictions pooled. The pooled value is a different quantity: it mixes folds fitted
# on different training sets and weights subjects, not folds, equally.
compare_metric_summary <- function(outer_scores, predictions, models) {
  quantities <- c("roc_auc", "log_loss", "average_precision", "brier", "prevalence")
  do.call(rbind, lapply(models, function(model) {
    part <- outer_scores[outer_scores$model == model, ]
    held <- predictions[predictions$model == model, ]
    pooled <- compare_probability_metrics(held$observed, held$probability)
    data.frame(
      model = model, metric = quantities, n_outer_folds = nrow(part),
      n_folds_defined = vapply(quantities, function(q) sum(!is.na(part[[q]])), integer(1)),
      mean_of_fold_scores = vapply(quantities, function(q) compare_mean(part[[q]]), numeric(1)),
      sd_of_fold_scores = vapply(quantities, function(q) compare_sd(part[[q]]), numeric(1)),
      min_fold_score = vapply(quantities, function(q) suppressWarnings(min(part[[q]], na.rm = TRUE)), numeric(1)),
      max_fold_score = vapply(quantities, function(q) suppressWarnings(max(part[[q]], na.rm = TRUE)), numeric(1)),
      pooled_out_of_fold = unname(unlist(pooled[quantities])),
      evidence = "Model-comparison evidence (outer assessment folds).", row.names = NULL
    )
  }))
}

# predictions: data frame with model, observed, probability. models: names. bins: bin count.
# scope: label stored in the table. Returns binned calibration for each model.
compare_calibration_table <- function(predictions, models, bins, scope) {
  do.call(rbind, lapply(models, function(model) {
    part <- predictions[predictions$model == model, ]
    cbind(scope = scope, model = model, compare_calibration_bins(part$observed, part$probability, bins))
  }))
}

# predictions: model, observed, probability. models: names. title: names the evidence shown.
# Returns a precision-recall plot per model with a dashed prevalence baseline.
compare_pr_plot <- function(predictions, models, title) {
  curves <- do.call(rbind, lapply(models, function(model) {
    part <- predictions[predictions$model == model, ]
    points <- compare_pr_points(part$observed, part$probability)
    data.frame(model = model, recall = c(0, points$recall),
               precision = c(points$precision[1], points$precision))
  }))
  baseline <- data.frame(model = models, prevalence = vapply(models, function(model) {
    mean(predictions$observed[predictions$model == model])
  }, numeric(1)))
  curves$model <- factor(curves$model, levels = models)
  baseline$model <- factor(baseline$model, levels = models)
  ggplot2::ggplot(curves, ggplot2::aes(recall, precision)) +
    ggplot2::geom_hline(data = baseline, ggplot2::aes(yintercept = prevalence),
                        linetype = "dashed", color = "grey40") +
    ggplot2::geom_step(direction = "vh") +
    ggplot2::facet_wrap(ggplot2::vars(model)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(x = "Recall", y = "Precision", title = title,
                  caption = "Dashed line: prevalence (precision of a no-skill classifier).") +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0),
                   plot.title = ggplot2::element_text(size = 10))
}

# bins: output of compare_calibration_table(). title: names the evidence shown.
# Returns observed rate against mean predicted probability for non-empty bins; labels are bin counts.
compare_calibration_plot <- function(bins, models, title) {
  bins <- bins[bins$n > 0L, ]
  bins$model <- factor(bins$model, levels = models)
  ggplot2::ggplot(bins, ggplot2::aes(mean_predicted, observed_rate)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey40") +
    ggplot2::geom_line(color = "grey60") +
    ggplot2::geom_point() +
    ggplot2::geom_text(ggplot2::aes(label = n), vjust = -0.9, size = 3) +
    ggplot2::facet_wrap(ggplot2::vars(model)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(-0.05, 1.1)) +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::labs(x = "Mean predicted probability in bin", y = "Observed positive rate",
                  title = title,
                  caption = "Numbers are subjects per bin. Dashed line: perfect calibration.") +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0),
                   plot.title = ggplot2::element_text(size = 10))
}

# ---- Run the comparison ----

# grid: candidates of one model. used: row index. Returns one row of used_<parameter>
# columns for every tuning parameter (NA for parameters the model does not have).
compare_used_values <- function(grid, used) {
  values <- grid[used, compare_parameter_columns, drop = FALSE]
  names(values) <- paste0("used_", names(values))
  row.names(values) <- NULL
  values
}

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
  settings <- compare_settings(spec)
  models <- names(grids)
  overrides <- compare_overrides(spec, grids)
  reporting <- compare_report_settings(spec)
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
  prediction_tables <- threshold_tables <- list()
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
                                     input$y[training], inner, settings)
      inner_oof <- attr(scores, "oof")
      attr(scores, "oof") <- NULL
      ranked <- compare_rank(scores, grid, spec$metric, spec$selection)
      recommended <- which(ranked$recommended)
      used <- if (is.null(overrides[[model]])) recommended else overrides[[model]]$row
      # Refit on the full outer training set; predict the assessment rows.
      probability <- compare_predict(model, grid, input$x[training, , drop = FALSE],
                                     input$y[training], input$x[assessment, , drop = FALSE],
                                     settings)
      probability <- compare_used_probability(probability, grid, used,
                                              paste("outer fold", split, "refit"))
      if (reporting$report) {
        # The threshold uses the inner out-of-fold predictions of this outer training set only.
        threshold_tables[[length(threshold_tables) + 1L]] <- compare_threshold_row(
          "outer_assessment", split, model, grid$candidate[used],
          input$y[training], inner_oof[, used], input$y[assessment], probability, reporting,
          sprintf("inner out-of-fold predictions in outer training set %d (setting used)", split))
      }
      key <- data.frame(outer_fold = split, model = model)
      score_tables[[length(score_tables) + 1L]] <- cbind(key, scores)
      summary_tables[[length(summary_tables) + 1L]] <- cbind(key, ranked[compare_summary_columns])
      selected_tables[[length(selected_tables) + 1L]] <- cbind(
        data.frame(
          outer_fold = split, model = model, metric = spec$metric, rule = spec$selection,
          recommended_setting = grid$candidate[recommended], used_setting = grid$candidate[used],
          override = !is.null(overrides[[model]]), override_reason = reason_for(model)
        ),
        compare_used_values(grid, used)
      )
      prediction_tables[[length(prediction_tables) + 1L]] <- data.frame(
        subject_id = subject(assessment), outer_fold = split, model = model,
        observed = input$y[assessment], probability = probability,
        used_setting = grid$candidate[used]
      )
    }
  }
  bind <- function(parts) do.call(rbind, c(parts, list(make.row.names = FALSE)))
  predictions <- bind(prediction_tables)
  outer_scores <- bind(lapply(split(predictions, list(predictions$outer_fold, predictions$model),
                                    drop = TRUE), function(part) {
    metrics <- compare_probability_metrics(part$observed, part$probability)
    cbind(data.frame(outer_fold = part$outer_fold[1], model = part$model[1], n_assessed = nrow(part)),
          metrics[c("n_positive", "roc_auc", "log_loss", "prevalence", "average_precision", "brier")])
  }))
  outer_scores <- outer_scores[order(match(outer_scores$model, models), outer_scores$outer_fold), ]
  row.names(outer_scores) <- NULL
  comparison <- compare_models_table(outer_scores, models, spec$metric)
  differences <- compare_paired_differences(outer_scores, models, spec$metric)
  metric_summary <- compare_metric_summary(outer_scores, predictions, models)
  outer_calibration <- compare_calibration_table(predictions, models, reporting$bins,
                                                 "outer_assessment_pooled_out_of_fold")
  outer_thresholds <- if (reporting$report) bind(threshold_tables)

  # Optional holdout: tune the chosen family on all development rows, refit, evaluate.
  holdout_tables <- NULL
  if (any(holdout)) {
    chosen <- comparison$model[comparison$rank_by_mean == 1L]
    grid <- grids[[chosen]]
    inner <- stratified_folds(strata[development], inner_folds, spec$seed + 2L + outer_folds)
    scores <- compare_inner_scores(chosen, grid, input$x[development, , drop = FALSE],
                                   input$y[development], inner, settings)
    development_oof <- attr(scores, "oof")
    attr(scores, "oof") <- NULL
    ranked <- compare_rank(scores, grid, spec$metric, spec$selection)
    recommended <- which(ranked$recommended)
    used <- if (is.null(overrides[[chosen]])) recommended else overrides[[chosen]]$row
    test <- which(holdout)
    probability <- compare_predict(chosen, grid, input$x[development, , drop = FALSE],
                                   input$y[development], input$x[test, , drop = FALSE], settings)
    probability <- compare_used_probability(probability, grid, used, "holdout refit")
    holdout_scored <- data.frame(model = chosen, observed = input$y[test], probability = probability)
    holdout_probability <- compare_probability_metrics(input$y[test], probability)
    holdout_calibration <- compare_calibration_table(holdout_scored, chosen, reporting$bins,
                                                     "holdout")
    holdout_thresholds <- if (reporting$report) compare_threshold_row(
      "holdout", NA_integer_, chosen, grid$candidate[used], input$y[development],
      development_oof[, used], input$y[test], probability, reporting,
      "development cross-validation (inner out-of-fold) predictions of the setting used")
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
        roc_auc = holdout_probability$roc_auc, log_loss = holdout_probability$log_loss,
        prevalence = holdout_probability$prevalence,
        average_precision = holdout_probability$average_precision,
        brier = holdout_probability$brier,
        evidence = "Holdout: single evaluation, not used for tuning or model choice."
      ),
      holdout_calibration_bins = holdout_calibration,
      holdout_thresholds = holdout_thresholds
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
  threshold_output <- NULL
  if (reporting$report) {
    threshold_output <- list(
      outer_thresholds = outer_thresholds,
      outer_threshold_summary = compare_threshold_summary(outer_thresholds, models)
    )
  }
  tables <- c(
    list(
      model_comparison = comparison, paired_differences = differences,
      outer_scores = outer_scores, probability_metrics = metric_summary,
      selected_settings = bind(selected_tables),
      candidate_summary = bind(summary_tables), candidate_scores = bind(score_tables),
      outer_predictions = predictions, outer_calibration_bins = outer_calibration,
      outer_folds = fold_assignments, inner_folds = bind(inner_tables), metric_data = metric_data
    ),
    threshold_output,
    Filter(Negate(is.null), holdout_tables)
  )

  figures <- list(
    precision_recall = compare_pr_plot(predictions, models,
      "Outer assessment: out-of-fold predictions pooled across folds (model-comparison evidence)"),
    calibration = compare_calibration_plot(outer_calibration, models,
      "Outer assessment: out-of-fold predictions pooled across folds (model-comparison evidence)")
  )
  if (any(holdout)) {
    holdout_title <- sprintf("Holdout: %s, n = %d (single evaluation; model chosen from outer scores)",
                             chosen, length(test))
    figures$holdout_precision_recall <- compare_pr_plot(holdout_scored, chosen, holdout_title)
    figures$holdout_calibration <- compare_calibration_plot(holdout_calibration, chosen, holdout_title)
  }

  caption <- paste("Outer assessment scores are model-comparison evidence. If a model family",
                   "is chosen from them, the best score is not an independent evaluation.")
  list(
    tables = tables,
    plot = compare_plot(outer_scores, models, spec$metric, caption),
    figures = figures,
    annotation = caption,
    summary_only = c("outer_folds", "inner_folds", "candidate_scores", "outer_predictions",
                     "holdout_predictions", "holdout_tuning_folds", "holdout_candidate_scores"),
    methods = compare_methods(spec, input, grids, overrides, outer, holdout, stratified_by,
                              comparison, tables$holdout_metrics, reporting)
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
                            comparison, holdout_metrics, reporting) {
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
  settings <- compare_settings(spec)
  model_text <- c(
    ridge = "Ridge and elastic-net logistic regression (glmnet) standardized predictors with the fitting rows.",
    elastic_net = NULL,
    pca_lda = paste("PCA + LDA centered, scaled and rotated predictors (prcomp) and fitted linear",
                    "discriminant analysis on the leading components with class priors from the fitting rows."),
    decision_tree = "Decision trees (rpart) were classification trees; a root-only tree is a valid fit.",
    random_forest = sprintf(paste("Random forests (ranger) were probability forests of %d trees with",
                                  "seed %d and %d thread(s)."),
                            settings$forest_trees, settings$seed, settings$threads),
    boosted_tree = sprintf(paste("Boosted trees (xgboost) used binary logistic boosting for a fixed number",
                                 "of rounds per candidate, with no early stopping, seed %d and %d thread(s)."),
                           settings$seed, settings$threads),
    neural_network = sprintf(paste("Neural networks (nnet) had one hidden layer and a logistic output,",
                                   "with predictors scaled using the fitting rows, at most %d iterations,",
                                   "and initialization seed %d. A fit that did not converge was recorded and",
                                   "could not be selected."),
                             settings$nn_maxit, settings$seed)
  )
  selected_text <- model_text[unique(sub("elastic_net", "ridge", names(grids)))]
  preprocessing <- paste(
    paste(unlist(selected_text), collapse = " "),
    "Any scaling or rotation used only the rows used to fit each model and was then applied to the",
    "validation or assessment rows. Each model returned the probability of the positive level.",
    paste0("Candidate grids were ", paste(grid_text, collapse = ". "), "."))

  selection <- sprintf(paste(
    "Within each outer training set, settings were chosen using inner-fold %s only, selecting by",
    "%s (%s values are better). Each candidate's mean, SD and win count were recorded.",
    "Remaining ties went to the simpler setting, in the order: larger ridge or elastic-net lambda",
    "then larger alpha; fewer PCA components; larger tree cp then smaller maxdepth; smaller forest",
    "mtry; smaller boosting max_depth, then fewer rounds, then smaller learning rate; fewer hidden",
    "units then larger decay. The chosen setting was refit on the full outer training set and used to",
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
      "(ROC AUC %.3f, log loss %.3f, average precision %.3f, Brier score %.3f; prevalence %.3f)."),
      holdout_metrics$n_holdout, holdout_metrics$model, holdout_metrics$roc_auc,
      holdout_metrics$log_loss, holdout_metrics$average_precision, holdout_metrics$brier,
      holdout_metrics$prevalence)
  }
  probability_text <- sprintf(paste(
    "Each outer fold and the holdout were also scored by average precision (the area under the",
    "step-wise precision-recall curve, summing the gain in recall times the precision at each distinct",
    "score; subjects with equal scores enter together), positive-class prevalence, and the Brier",
    "score. Fold-level values are reported with their mean and SD across outer folds; the same",
    "measures on all out-of-fold predictions pooled are labeled pooled_out_of_fold and are a",
    "different quantity. Calibration uses %d equal-width probability bins on the pooled out-of-fold",
    "predictions (and on the holdout). These measures do not affect model ranking, which uses %s."),
    reporting$bins, metric_name)
  threshold_text <- ""
  if (reporting$report) {
    how <- if (reporting$rule == "fixed") {
      sprintf("a fixed probability threshold of %g", reporting$fixed)
    } else {
      paste("a threshold learned in each outer training set (and, for the holdout, on the development",
            "subjects) as the observed inner out-of-fold probability that maximized balanced accuracy;",
            "ties went to the value closest to 0.5, then to the smaller value. Assessment and holdout",
            "subjects were never used to choose it")
    }
    threshold_text <- sprintf(paste(
      "Classes were called with %s. A subject was called positive when its probability was greater",
      "than or equal to the threshold, so a probability exactly at the threshold is positive.",
      "TP, FP, TN, FN, sensitivity, specificity, precision, and balanced accuracy were computed per",
      "outer fold and for the holdout; a rate with a zero denominator is missing and balanced",
      "accuracy is missing if either of its rates is."), how)
  }
  notes <- if (is.null(spec$notes)) "" else spec$notes
  paragraphs <- c(design, preprocessing, selection, override_text, evidence, probability_text,
                  threshold_text, holdout_text, notes)
  paste(paragraphs[nzchar(paragraphs)], collapse = "\n\n")
}
