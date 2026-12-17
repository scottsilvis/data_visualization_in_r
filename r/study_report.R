# study_report.R
# Purpose: Render the completed study results as an HTML report.
# Reads the PNG files from the run folder and embeds them in the report.
# Links to supporting files use paths relative to the report.

# title, path, timestamp: single strings for the report title, run directory,
# and displayed time. records: named list of analysis results or errors.
# Writes report.html in path.
write_study_report <- function(title, path, timestamp, records) {
  tags <- htmltools::tags
  # ---- Build one section per analysis ----
  sections <- lapply(names(records), function(name) {
    record <- records[[name]]
    if (!is.null(record$error)) {
      return(tags$section(tags$h2(name), tags$p(paste("Failed:", record$error))))
    }
    tables <- lapply(names(record$tables), function(label) {
      data <- record$tables[[label]]
      # Subject-level and long tables are linked, not rendered inline.
      if (label %in% record$summary_only) {
        return(tags$div(
          tags$h3(gsub("_", " ", label)),
          tags$p(sprintf("%d rows. ", nrow(data)),
                 tags$a(href = paste0(name, "/", label, ".csv"), "Download CSV"))
        ))
      }
      header <- lapply(names(data), tags$th)
      body <- lapply(seq_len(nrow(data)), function(i) {
        values <- lapply(data, function(column) {
          value <- column[i]
          tags$td(if (is.na(value)) "" else format(value, digits = 6))
        })
        # Unnamed so each cell becomes a child, not a row attribute.
        do.call(tags$tr, unname(values))
      })
      tags$div(
        tags$h3(gsub("_", " ", label)),
        tags$p(tags$a(href = paste0(name, "/", label, ".csv"), "Download CSV")),
        tags$table(tags$thead(do.call(tags$tr, header)), tags$tbody(body))
      )
    })
    image <- function(file, alt) {
      tags$img(src = base64enc::dataURI(file = file.path(path, name, file),
                                       mime = "image/png"), alt = alt)
    }
    tags$section(
      tags$h2(name),
      tags$p(paste("Input:", record$input, "| MD5:", record$input_md5)),
      tags$h3("Methods"), lapply(strsplit(record$methods, "\n\n", fixed = TRUE)[[1]], tags$p),
      if (length(record$warnings)) tags$p(paste("Warnings:", paste(record$warnings, collapse = " | "))),
      tables,
      tags$figure(image("figure.png", paste(name, "analysis figure")),
                  if (!is.null(record$annotation)) tags$figcaption(record$annotation)),
      lapply(names(record$figures), function(figure) {
        tags$figure(image(paste0(figure, ".png"), gsub("_", " ", figure)))
      }),
      if (!is.null(record$diagnostic)) tags$div(
        tags$h3("Model diagnostics"),
        tags$p("Inspect residuals against fitted values for systematic patterns and unequal spread."),
        image("residuals.png", "Residuals versus fitted values")
      )
    )
  })

  # ---- Assemble and write the report ----
  document <- tags$html(lang = "en",
    tags$head(tags$meta(charset = "utf-8"), tags$title(title),
      tags$style("body{font:16px/1.5 system-ui;margin:2rem auto;padding:0 1rem;max-width:70rem;color:#202124}
                  section{margin:2.5rem 0}table{border-collapse:collapse}td,th{padding:.35rem .6rem;border:1px solid #ccc}
                  img{width:100%;max-width:650px;height:auto}figure{margin:1rem 0}")),
    tags$body(
      tags$h1(title), tags$p(timestamp),
      tags$p(tags$a(href = "methods.md", "Methods draft"), " \u00b7 ",
             tags$a(href = "00_run.R", "Executed run file"), " \u00b7 ",
             tags$a(href = "run-record.txt", "Run record")),
      sections
    )
  )
  writeLines(c("<!doctype html>", as.character(document)), file.path(path, "report.html"),
             useBytes = TRUE)
}
