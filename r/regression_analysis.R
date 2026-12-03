# regression_analysis.R
# Purpose: Linear (lm) and binary logistic (glm) regression with one primary predictor
# and optional adjustment covariates.
# Input: One CSV path (one row per subject) and one named analysis list from 00_run.R.
# Output: Tables, plot, caption text, and methods prose in the run_analysis() format.
# Logistic regression needs the lpSolve package to detect separation.

# ---- Prepare model data (shared) ----

# path: one CSV path, one row per subject with unique IDs.
# spec: analysis list with id, outcome, predictor (one column), covariates
#   (character vector of columns, or NULL), and categorical_levels (NULL, or a
#   named list: column name -> levels in order, first level is the reference).
#   Columns not listed in categorical_levels are numeric. For logistic models
#   spec also needs event and non_event, the two outcome labels.
# outcome_type: "numeric" or "binary" (binary outcomes become 0/1 event indicators).
# Returns a list with:
#   data: complete-case data frame with id, outcome, and x1, x2, ... (one per
#     model variable; numeric or factor with the declared levels)
#   variables: one row per model variable (variable, internal, role, type,
#     reference_level, levels)
#   missing: table of missing values per variable
#   excluded: data frame of excluded subjects (id, reason); zero rows if none
#   n_input: number of input rows
prepare_model_data <- function(path, spec, outcome_type) {
  predictor <- spec$predictor
  covariates <- spec$covariates
  if (length(predictor) != 1L || !is.character(predictor) || is.na(predictor)) {
    stop("Set predictor to one column name.")
  }
  if (!is.null(covariates) && (!is.character(covariates) || anyNA(covariates))) {
    stop("Set covariates to a character vector of column names, or NULL.")
  }
  variables <- c(predictor, covariates)
  columns <- c(spec$id, spec$outcome, variables)
  if (anyDuplicated(columns)) {
    stop("The ID, outcome, predictor, and covariate columns must all be different columns.")
  }
  declared <- spec$categorical_levels
  if (!is.null(declared) && (!is.list(declared) || is.null(names(declared)) ||
                             !all(names(declared) %in% variables))) {
    stop("Set categorical_levels to NULL or a named list whose names are the predictor or covariate columns.")
  }

  internal <- paste0("x", seq_along(variables))
  data <- read_study_csv(path, columns, c("id", "outcome", internal))
  if (anyNA(data$id)) stop("ID values must be present.")
  if (anyDuplicated(data$id)) stop("Repeated observation keys: id")

  # Outcome: numeric, or a 0/1 event indicator from explicit labels.
  if (outcome_type == "numeric") {
    data$outcome <- parse_numeric(data$outcome, spec$outcome)
  } else {
    labels <- c(spec$event, spec$non_event)
    if (!is.character(labels) || length(labels) != 2L || anyNA(labels) || anyDuplicated(labels)) {
      stop("Set event and non_event to two different outcome labels.")
    }
    unknown <- setdiff(unique(data$outcome[!is.na(data$outcome)]), labels)
    if (length(unknown)) {
      stop(spec$outcome, " has values other than the event and non_event labels: ",
           paste(unknown, collapse = ", "))
    }
    data$outcome <- ifelse(is.na(data$outcome), NA_integer_, as.integer(data$outcome == spec$event))
  }

  # Predictor and covariates: numeric unless levels are declared.
  variable_table <- data.frame(
    variable = variables, internal = internal,
    role = c("predictor", rep("covariate", length(covariates))),
    type = "numeric", reference_level = NA_character_, levels = NA_character_
  )
  for (i in seq_along(variables)) {
    levels_i <- declared[[variables[i]]]
    values <- data[[internal[i]]]
    if (is.null(levels_i)) {
      data[[internal[i]]] <- tryCatch(
        parse_numeric(values, variables[i]),
        error = function(e) stop(conditionMessage(e),
                                 " If ", variables[i], " is categorical, list its levels in categorical_levels.",
                                 call. = FALSE)
      )
      next
    }
    if (!is.character(levels_i) || length(levels_i) < 2L || anyNA(levels_i) || anyDuplicated(levels_i)) {
      stop("Declare at least two unique levels for ", variables[i], " in categorical_levels.")
    }
    unlisted <- setdiff(unique(values[!is.na(values)]), levels_i)
    if (length(unlisted)) {
      stop(variables[i], " has values not listed in categorical_levels: ", paste(unlisted, collapse = ", "))
    }
    categorical <- factor(values, levels = levels_i)
    # Use the declared reference even if the R session uses other contrasts.
    contrasts(categorical) <- stats::contr.treatment(levels_i)
    data[[internal[i]]] <- categorical
    variable_table$type[i] <- "categorical"
    variable_table$reference_level[i] <- levels_i[1]
    variable_table$levels[i] <- paste(levels_i, collapse = ", ")
  }

  # Complete cases: report what was dropped and why.
  model_columns <- c("outcome", internal)
  readable <- c(spec$outcome, variables)
  missing_cells <- is.na(data[model_columns])
  complete <- !apply(missing_cells, 1, any)
  reasons <- character(0)
  if (any(!complete)) {
    reasons <- apply(missing_cells[!complete, , drop = FALSE], 1, function(row) {
      paste("missing", paste(readable[row], collapse = ", "))
    })
  }
  missing <- data.frame(variable = readable, missing = as.integer(colSums(missing_cells)))
  complete_data <- data[complete, c("id", model_columns), drop = FALSE]
  for (i in seq_along(variables)) {
    if (variable_table$type[i] == "categorical") {
      empty <- setdiff(levels(complete_data[[internal[i]]]),
                       unique(as.character(complete_data[[internal[i]]])))
      if (length(empty)) {
        stop("Level(s) of ", variables[i], " with no complete observations: ",
             paste(empty, collapse = ", "), ". Remove them from categorical_levels or fix missing data.")
      }
    }
  }
  list(data = complete_data, variables = variable_table, missing = missing,
       excluded = data.frame(id = data$id[!complete], reason = as.character(reasons)),
       n_input = nrow(data))
}

# variables: variable table from prepare_model_data(). Returns a model formula
# using the internal column names (outcome ~ x1 + x2 + ...).
model_formula <- function(variables) {
  stats::reformulate(variables$internal, response = "outcome")
}

# fit: an lm or glm object (or a model matrix with an "assign" attribute).
# variables: variable table from prepare_model_data().
# Returns one row per model coefficient: coefficient (R name), term (readable label),
# variable, and role (intercept, predictor, or covariate).
describe_terms <- function(fit, variables) {
  design <- if (is.matrix(fit)) fit else stats::model.matrix(fit)
  assignment <- attr(design, "assign")
  rows <- lapply(seq_len(ncol(design)), function(j) {
    coefficient <- colnames(design)[j]
    if (assignment[j] == 0L) {
      return(data.frame(coefficient = coefficient, term = "(Intercept)",
                        variable = "(Intercept)", role = "intercept"))
    }
    info <- variables[assignment[j], ]
    term <- info$variable
    if (info$type == "categorical") {
      level <- substring(coefficient, nchar(info$internal) + 1L)
      term <- sprintf("%s: %s vs %s", info$variable, level, info$reference_level)
    }
    data.frame(coefficient = coefficient, term = term, variable = info$variable, role = info$role)
  })
  do.call(rbind, rows)
}

# data: complete-case data frame; variables: variable table.
# Stops when there are too few subjects or the design matrix is rank-deficient.
# Returns the design matrix.
check_model_design <- function(data, variables) {
  design <- stats::model.matrix(model_formula(variables), data)
  if (nrow(design) <= ncol(design)) {
    stop(sprintf("Too few complete subjects (%d) for %d model parameters.", nrow(design), ncol(design)))
  }
  decomposition <- qr(design)
  if (decomposition$rank < ncol(design)) {
    aliased <- describe_terms(design, variables)$term[decomposition$pivot[(decomposition$rank + 1L):ncol(design)]]
    stop("The model is rank-deficient, so its coefficients cannot all be estimated. ",
         "These terms are exactly determined by the other terms: ", paste(aliased, collapse = "; "),
         ". Causes include duplicated or perfectly collinear columns, a constant column, or a ",
         "categorical level that is fully explained by another variable. Remove or combine those terms.")
  }
  design
}

# data: complete-case data frame; variables: variable table.
# Returns the one-row sample table shared by both regression workflows.
missing_summary <- function(prepared) {
  data.frame(
    n_input = prepared$n_input, n_complete = nrow(prepared$data),
    n_excluded = nrow(prepared$excluded)
  )
}

# variables: variable table. Returns a table of model variables with reference
# levels for the report (numeric variables have blank reference and levels).
variable_report <- function(variables) {
  report <- variables[c("variable", "role", "type", "reference_level", "levels")]
  report$reference_level[is.na(report$reference_level)] <- ""
  report$levels[is.na(report$levels)] <- ""
  report
}

# ---- Linear regression ----

# path: one CSV path. spec: analysis list (see prepare_model_data) plus
# confidence (proportion, default 0.95) and annotate (TRUE or FALSE).
# Returns tables, plot (residuals versus fitted), annotation, diagnostic (NULL), methods.
run_linear <- function(path, spec) {
  confidence <- check_confidence(spec)
  annotate <- check_annotate(spec)
  prepared <- prepare_model_data(path, spec, "numeric")
  data <- prepared$data
  check_model_design(data, prepared$variables)
  if (length(unique(data$outcome)) < 2L) stop("The outcome is constant among complete subjects.")
  fit <- stats::lm(model_formula(prepared$variables), data = data)
  fit_summary <- summary(fit)
  if (fit_summary$sigma < sqrt(.Machine$double.eps) * stats::sd(data$outcome)) {
    stop("The model fits the outcome perfectly, so standard errors and p-values are not meaningful.")
  }
  terms <- describe_terms(fit, prepared$variables)
  intervals <- stats::confint(fit, level = confidence)
  estimates <- fit_summary$coefficients
  coefficients <- data.frame(
    term = terms$term, variable = terms$variable, role = terms$role,
    estimate = unname(estimates[, "Estimate"]), std_error = unname(estimates[, "Std. Error"]),
    lower = unname(intervals[, 1]), upper = unname(intervals[, 2]), confidence = confidence,
    t_statistic = unname(estimates[, "t value"]), df = fit$df.residual,
    p_value = unname(estimates[, "Pr(>|t|)"])
  )
  model_summary <- data.frame(
    missing_summary(prepared), n_parameters = length(stats::coef(fit)),
    df_residual = fit$df.residual, r_squared = fit_summary$r.squared,
    adj_r_squared = fit_summary$adj.r.squared, residual_sd = fit_summary$sigma
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("n = %d complete subjects; R-squared %.3f (adjusted %.3f)",
                          model_summary$n_complete, model_summary$r_squared, model_summary$adj_r_squared)
  }
  residuals_data <- data.frame(fitted = unname(stats::fitted(fit)), residual = unname(stats::residuals(fit)))
  plot <- ggplot2::ggplot(residuals_data, ggplot2::aes(fitted, residual)) +
    ggplot2::geom_hline(yintercept = 0, color = "grey60") +
    ggplot2::geom_point(alpha = 0.7) + ggplot2::labs(x = "Fitted value")
  plot <- finish_plot(plot, "Residual", annotation)

  predictor <- prepared$variables[1, ]
  covariate_text <- if (nrow(prepared$variables) > 1L) {
    paste("adjusting for", paste(prepared$variables$variable[-1], collapse = ", "))
  } else "with no adjustment covariates"
  list(
    tables = list(model_summary = model_summary, coefficients = coefficients,
                  model_variables = variable_report(prepared$variables),
                  missing_values = prepared$missing, excluded_subjects = prepared$excluded),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "%s was modeled with ordinary least squares (stats::lm) on %s, %s.",
        "Categorical variables used treatment coding against the stated reference level; numeric",
        "variables enter linearly."
      ), spec$outcome, predictor$variable, covariate_text),
      sprintf(paste(
        "%d of %d subjects had complete data and were analyzed; %d were excluded for missing values.",
        "The model has %d parameters and %d residual degrees of freedom (R-squared %.3f)."
      ), model_summary$n_complete, model_summary$n_input, model_summary$n_excluded,
      model_summary$n_parameters, model_summary$df_residual, model_summary$r_squared),
      sprintf(paste(
        "Coefficients are reported with t-based %g%% confidence intervals and two-sided p-values.",
        "These rely on approximately linear effects, independent observations, constant residual",
        "variance, and roughly normal residuals; check the residual plot."
      ), confidence * 100),
      spec$notes
    )
  )
}

# ---- Logistic regression ----

# design: numeric model matrix (n by p, including the intercept column).
# event: 0/1 vector of outcomes. Uses the linear-programming check of Konis (2007)
# for complete and quasi-complete separation; requires the lpSolve package.
# Returns TRUE if some linear combination of the predictors separates the outcomes.
detect_separation <- function(design, event) {
  signs <- ifelse(event == 1, 1, -1)
  scaled <- design
  # Moving and rescaling a predictor leaves separability unchanged when the
  # model has an intercept. Center before the final scale so an offset does
  # not make the variation too small for the solver to detect.
  for (column in seq_len(ncol(design))[-1L]) {
    values <- design[, column]
    values <- values / max(abs(values))
    centered <- values - mean(values)
    scaled[, column] <- centered / max(abs(centered))
  }
  signed <- scaled * signs
  p <- ncol(signed)
  # beta = positive part - negative part, each limited to [0, 1].
  solution <- lpSolve::lp(
    direction = "max", objective.in = c(colSums(signed), -colSums(signed)),
    const.mat = rbind(cbind(signed, -signed), diag(2L * p)),
    const.dir = c(rep(">=", nrow(signed)), rep("<=", 2L * p)),
    const.rhs = c(rep(0, nrow(signed)), rep(1, 2L * p))
  )
  if (solution$status != 0) stop("The separation check did not finish (lpSolve status ", solution$status, ").")
  solution$objval > 1e-6
}

# path: one CSV path. spec: analysis list (see prepare_model_data) plus event and
# non_event labels, confidence (proportion, default 0.95), and annotate.
# Returns tables, plot (odds-ratio forest plot), annotation, diagnostic (NULL), methods.
run_logistic <- function(path, spec) {
  if (!requireNamespace("lpSolve", quietly = TRUE)) {
    stop("logistic_regression needs the lpSolve package to check for separation: install.packages(\"lpSolve\").")
  }
  confidence <- check_confidence(spec)
  annotate <- check_annotate(spec)
  prepared <- prepare_model_data(path, spec, "binary")
  data <- prepared$data
  events <- sum(data$outcome == 1L)
  non_events <- sum(data$outcome == 0L)
  if (events == 0L || non_events == 0L) {
    stop("Both the event (", spec$event, ") and non-event (", spec$non_event,
         ") labels must occur among complete subjects.")
  }
  design <- check_model_design(data, prepared$variables)
  if (detect_separation(design, data$outcome)) {
    stop("Complete or quasi-complete separation: a combination of the predictors perfectly ",
         "predicts the outcome for some or all subjects, so maximum-likelihood coefficients and ",
         "Wald intervals do not exist (they would diverge). Reduce or combine predictors or ",
         "categorical levels, collect more data, or use a penalized method such as Firth ",
         "regression outside this template.")
  }
  # Treat glm warnings (convergence, fitted probabilities of 0 or 1) as failures.
  fit <- tryCatch(
    stats::glm(model_formula(prepared$variables), family = stats::binomial(), data = data),
    warning = function(w) stop("glm reported a problem: ", conditionMessage(w), call. = FALSE)
  )
  if (!fit$converged) stop("The logistic model did not converge.")

  terms <- describe_terms(fit, prepared$variables)
  estimates <- summary(fit)$coefficients
  critical <- stats::qnorm(1 - (1 - confidence) / 2)
  estimate <- unname(estimates[, "Estimate"])
  standard_error <- unname(estimates[, "Std. Error"])
  coefficients <- data.frame(
    term = terms$term, variable = terms$variable, role = terms$role,
    log_odds = estimate, std_error = standard_error,
    lower = estimate - critical * standard_error, upper = estimate + critical * standard_error,
    confidence = confidence, interval = "Wald",
    z_statistic = unname(estimates[, "z value"]), p_value = unname(estimates[, "Pr(>|z|)"])
  )
  slopes <- coefficients[coefficients$role != "intercept", , drop = FALSE]
  adjusted <- if (nrow(prepared$variables) > 1L) "adjusted " else ""
  meaning <- vapply(seq_len(nrow(slopes)), function(i) {
    info <- prepared$variables[prepared$variables$variable == slopes$variable[i], ]
    if (info$type == "numeric") {
      sprintf("%sodds of %s per one-unit increase in %s", adjusted, spec$event, info$variable)
    } else {
      sprintf("%sodds of %s for %s", adjusted, spec$event, slopes$term[i])
    }
  }, character(1))
  odds_ratios <- data.frame(
    term = slopes$term, variable = slopes$variable, role = slopes$role,
    odds_ratio = exp(slopes$log_odds), lower = exp(slopes$lower), upper = exp(slopes$upper),
    confidence = confidence, interval = "Wald", p_value = slopes$p_value,
    interpretation = meaning
  )
  sample <- data.frame(
    missing_summary(prepared), event = spec$event, n_events = events,
    non_event = spec$non_event, n_non_events = non_events,
    null_deviance = fit$null.deviance, residual_deviance = fit$deviance, aic = fit$aic,
    converged = fit$converged, iterations = fit$iter, separation = "none detected"
  )
  annotation <- NULL
  if (annotate) {
    annotation <- sprintf("n = %d complete subjects, %d events (%s); Wald %g%% intervals",
                          sample$n_complete, events, spec$event, confidence * 100)
  }
  plot <- ggplot2::ggplot(odds_ratios, ggplot2::aes(odds_ratio, term)) +
    ggplot2::geom_vline(xintercept = 1, color = "grey60") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lower, xmax = upper), width = 0.2, orientation = "y") +
    ggplot2::geom_point() + ggplot2::scale_x_log10() +
    ggplot2::labs(x = sprintf("Odds ratio of %s (log scale, Wald interval)", spec$event))
  plot <- finish_plot(plot, NULL, annotation)

  predictor <- prepared$variables[1, ]
  list(
    tables = list(analysis_sample = sample, coefficients = coefficients, odds_ratios = odds_ratios,
                  model_variables = variable_report(prepared$variables),
                  missing_values = prepared$missing, excluded_subjects = prepared$excluded),
    plot = plot, annotation = annotation, diagnostic = NULL,
    methods = paste(
      sprintf(paste(
        "The odds of %s = %s (versus %s) were modeled with logistic regression (stats::glm,",
        "binomial family, logit link) on %s%s. Categorical variables used treatment coding against",
        "the stated reference level."
      ), spec$outcome, spec$event, spec$non_event, predictor$variable,
      if (nrow(prepared$variables) > 1L) paste(", adjusting for", paste(prepared$variables$variable[-1], collapse = ", ")) else ""),
      sprintf(paste(
        "%d of %d subjects had complete data and were analyzed (%d events, %d non-events);",
        "%d were excluded for missing values."
      ), sample$n_complete, sample$n_input, events, non_events, sample$n_excluded),
      sprintf(paste(
        "Coefficients are on the log-odds scale. Odds ratios are exp(coefficient). Intervals are",
        "Wald intervals (estimate +/- %.3g standard errors, %g%% level) and p-values are Wald z tests;",
        "they are approximate and can be unreliable with few events."
      ), critical, confidence * 100),
      paste(
        "The fit converged, and a linear-programming check (lpSolve) found no complete or",
        "quasi-complete separation. Observations are assumed independent."
      ),
      spec$notes
    )
  )
}
