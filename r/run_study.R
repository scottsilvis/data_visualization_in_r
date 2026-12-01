# run_study.R
# Purpose: Run the requested analyses and write one timestamped output folder.
# Inputs: The study configuration and analysis names from 00_run.R.
# Outputs: Results, figures, report, methods draft, and provenance for the run.
# A failed analysis is recorded in the report and the command exits with an error.

# ---- Collect Git information ----

# Returns the commit and working-tree status as character vectors.
git_metadata <- function() {
  git <- Sys.which("git")
  if (!nzchar(git)) return(list(commit = NA_character_, status = NA_character_))
  read_git <- function(args) {
    result <- suppressWarnings(system2(git, args, stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(result, "status"))) return(NA_character_)
    result
  }
  list(commit = read_git(c("rev-parse", "HEAD")),
       status = read_git(c("status", "--porcelain")))
}

# ---- Run and export the study ----

# study: named list from 00_run.R. analyses: vector of configured analysis names.
# On success, returns the output folder path invisibly.
run_study <- function(study, analyses = names(study$analyses)) {
  required <- c("readr", "emmeans", "nlme", "ggplot2", "htmltools", "base64enc", "ragg")
  installed <- vapply(required, requireNamespace, logical(1), quietly = TRUE)
  if (!all(installed)) stop("Missing R packages: ", paste(required[!installed], collapse = ", "))
  if (!length(analyses) || anyDuplicated(analyses) ||
      !all(analyses %in% names(study$analyses)) ||
      !all(grepl("^[A-Za-z][A-Za-z0-9_-]*$", analyses))) {
    stop("Select unique analysis names from 00_run.R using letters, digits, underscores or hyphens.")
  }
  if (!study$timezone %in% c("UTC", OlsonNames())) stop("Use a valid IANA timezone.")

  # Capture the timestamp and source information before analysis starts.
  started <- Sys.time()
  timestamp <- format(started, "%Y-%m-%d %H:%M:%S %Z", tz = study$timezone)
  path <- paste0("results_", format(started, "%Y-%m-%d_%H-%M-%S", tz = study$timezone))
  git <- git_metadata()
  if (!dir.create(path, showWarnings = FALSE)) {
    stop("Could not create ", path, ". If a run already started this second, retry.")
  }
  if (!file.copy("00_run.R", file.path(path, "00_run.R"))) stop("Could not save the run file.")
  dput(study, file = file.path(path, "settings.R"))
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
      ggplot2::ggsave(file.path(folder, "residuals.png"), result$diagnostic,
                      device = ragg::agg_png, width = 6.5, height = 4.5, dpi = 150)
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
    template_start = study$template_start, study_commit = git$commit, git_status = git$status,
    analyses = details, packages = packages, session = capture.output(utils::sessionInfo())
  )
  dput(run_record, file = file.path(path, "run-record.txt"))
  write_study_report(study$title, path, timestamp, records)
  message("Report: ", normalizePath(file.path(path, "report.html")))
  failed <- names(records)[vapply(records, function(x) !is.null(x$error), logical(1))]
  if (length(failed)) stop("Failed analyses: ", paste(failed, collapse = ", "), ". See the report.")
  invisible(path)
}
