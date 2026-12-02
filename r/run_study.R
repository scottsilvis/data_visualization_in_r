# run_study.R
# Purpose: Run the requested analyses and write one timestamped output folder.
# Inputs: The study configuration and analysis names from 00_run.R.
# Outputs: Results, figures, report, methods draft, and provenance for the run.
# A failed analysis is recorded in the report and the command exits with an error.

# ---- Collect Git information ----

# Returns the fork's first-analysis commit, current HEAD, and working-tree status.
# The local Git tag preserves the first commit across runs in this clone.
git_metadata <- function() {
  metadata <- list(first_commit = NA_character_, commit = NA_character_,
                   status = NA_character_)
  git <- Sys.which("git")
  if (!nzchar(git)) return(metadata)

  read_git <- function(args) {
    result <- suppressWarnings(system2(git, args, stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(result, "status"))) return(NA_character_)
    result
  }
  # Only record a baseline when running from the root of a Git checkout.
  if (!identical(read_git(c("rev-parse", "--show-prefix")), "")) {
    return(metadata)
  }
  metadata$commit <- read_git(c("rev-parse", "--verify", "HEAD"))
  metadata$status <- read_git(c("status", "--porcelain"))
  if (is.na(metadata$commit)) return(metadata)

  tag <- "study-analysis-start"
  tag_revision <- paste0("refs/tags/", tag, "^{commit}")
  metadata$first_commit <- read_git(c("rev-parse", "--verify", tag_revision))
  if (is.na(metadata$first_commit)) {
    # Git refuses to overwrite an existing tag, including one made by a
    # concurrent run. Read it again to obtain the recorded baseline.
    read_git(c("-c", "tag.gpgSign=false", "tag", tag, metadata$commit))
    metadata$first_commit <- read_git(c("rev-parse", "--verify", tag_revision))
    if (is.na(metadata$first_commit)) {
      warning("Could not record the first analysis commit as the Git tag ", tag, ".")
    }
  }
  metadata
}

# ---- Run and export the study ----

# study: named list from 00_run.R. analyses: vector of configured analysis names.
# On success, returns the output folder path invisibly.
run_study <- function(study, analyses = names(study$analyses)) {
  required <- c("readr", "ggplot2", "htmltools", "base64enc", "ragg")
  if (!length(analyses) || anyDuplicated(analyses) ||
      !all(analyses %in% names(study$analyses)) ||
      !all(grepl("^[A-Za-z][A-Za-z0-9_-]*$", analyses))) {
    stop("Select unique analysis names from 00_run.R using letters, digits, underscores or hyphens.")
  }
  if (!study$timezone %in% c("UTC", OlsonNames())) stop("Use a valid IANA timezone.")

  methods <- vapply(study$analyses[analyses], function(spec) spec$method, character(1))
  # Each workflow requires its modelling packages only when selected.
  if (any(methods %in% c("one_way_anova", "repeated_measures"))) required <- c(required, "emmeans")
  if ("repeated_measures" %in% methods) required <- c(required, "nlme")
  if ("ridge_logistic" %in% methods) required <- c(required, "glmnet")
  # classification_compare needs a modelling package only for the models selected.
  for (spec in study$analyses[analyses][methods == "classification_compare"]) {
    models <- if (is.null(spec$models)) compare_default_models else spec$models
    if (any(c("ridge", "elastic_net") %in% models)) required <- c(required, "glmnet")
    required <- c(required, c(
      pca_lda = "MASS", decision_tree = "rpart", random_forest = "ranger",
      boosted_tree = "xgboost", neural_network = "nnet"
    )[intersect(models, c("pca_lda", "decision_tree", "random_forest", "boosted_tree",
                          "neural_network"))])
  }
  required <- unique(required)
  # The separation check in logistic_regression uses a linear program.
  if ("logistic_regression" %in% methods) required <- c(required, "lpSolve")
  installed <- vapply(required, requireNamespace, logical(1), quietly = TRUE)
  if (!all(installed)) stop("Missing R packages: ", paste(required[!installed], collapse = ", "))

  # Capture the timestamp and source information before analysis starts.
  started <- Sys.time()
  timestamp <- format(started, "%Y-%m-%d %H:%M:%S %Z", tz = study$timezone)
  path <- paste0("results_", format(started, "%Y-%m-%d_%H-%M-%S", tz = study$timezone))
  if (!dir.create(path, showWarnings = FALSE)) {
    stop("Could not create ", path, ". If a run already started this second, retry.")
  }
  if (!file.copy("00_run.R", file.path(path, "00_run.R"))) stop("Could not save the run file.")
  dput(study, file = file.path(path, "settings.R"))
  git <- git_metadata()
  packages <- vapply(required, function(pkg) as.character(utils::packageVersion(pkg)), character(1))

  # Keep one record per analysis so a failure can appear beside completed results.
  records <- setNames(vector("list", length(analyses)), analyses)
  for (name in analyses) {
    spec <- study$analyses[[name]]
    warnings <- character()
    input <- md5 <- NULL
    records[[name]] <- tryCatch(withCallingHandlers({
      input <- study$datasets[[spec$data]]
      if (length(input) != 1L || !file.exists(input)) stop("Dataset file is missing: ", spec$data)
      md5 <- unname(tools::md5sum(input))
      result <- run_analysis(input, spec)
      if (is.na(md5) || !identical(md5, unname(tools::md5sum(input)))) {
        stop("Could not verify input fingerprint: ", input)
      }
      folder <- file.path(path, name)
      if (!dir.create(folder)) stop("Could not create analysis output folder.")
      for (table in names(result$tables)) {
        utils::write.csv(result$tables[[table]], file.path(folder, paste0(table, ".csv")),
                         row.names = FALSE, na = "")
      }
      ggplot2::ggsave(file.path(folder, "figure.png"), result$plot,
                      device = ragg::agg_png, width = 6.5, height = 4.5, dpi = 300)
      # Optional named list of extra ggplots, written as <name>.png beside figure.png.
      for (figure in names(result$figures)) {
        ggplot2::ggsave(file.path(folder, paste0(figure, ".png")), result$figures[[figure]],
                        device = ragg::agg_png, width = 6.5, height = 4.5, dpi = 300)
      }
      if (!is.null(result$diagnostic)) {
        ggplot2::ggsave(file.path(folder, "residuals.png"), result$diagnostic,
                        device = ragg::agg_png, width = 6.5, height = 4.5, dpi = 150)
      }
      result$input <- input
      result$input_md5 <- md5
      result$warnings <- warnings
      result
    }, warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) list(error = conditionMessage(e), warnings = warnings,
                                input = input, input_md5 = md5))
  }
  # Write the shared methods draft, provenance, and report after all analyses.
  methods <- unlist(lapply(names(records), function(name) {
    record <- records[[name]]
    if (is.null(record$error)) c(paste("##", name), "", record$methods, "")
  }))
  writeLines(c("# Methods", "", methods), file.path(path, "methods.md"), useBytes = TRUE)
  details <- lapply(records, function(record) record[c("input", "input_md5", "warnings", "error")])
  run_record <- list(
    timestamp = timestamp, timezone = study$timezone,
    study_first_analysis_commit = git$first_commit,
    study_commit = git$commit, git_status = git$status,
    analyses = details, packages = packages, session = capture.output(utils::sessionInfo())
  )
  dput(run_record, file = file.path(path, "run-record.txt"))
  write_study_report(study$title, path, timestamp, records)
  message("Report: ", normalizePath(file.path(path, "report.html")))
  failed <- names(records)[vapply(records, function(x) !is.null(x$error), logical(1))]
  if (length(failed)) stop("Failed analyses: ", paste(failed, collapse = ", "), ". See the report.")
  invisible(path)
}
