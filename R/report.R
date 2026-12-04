#' Write a check report
#'
#' Writes the findings of [run_nmpk_checks()] to a single HTML file: how the
#' checks were run, the findings to review, and for each one the rule that was
#' applied, what to do about it, and the affected records and subjects. The
#' file needs no other file and no software beyond a web browser; print it from
#' the browser to get a PDF.
#'
#' @param findings The findings returned by [run_nmpk_checks()].
#' @param file Path of the HTML file to write.
#' @param title Title of the report.
#' @param dataset Name of the dataset that was checked, shown in the report.
#' @param detail Which checks are described in detail: `"review"` for the
#'   checks that flagged or failed, `"all"` for every check that ran. Every
#'   check is listed in the report either way.
#' @param triage Optional data frame of review decisions with the columns
#'   `check_id`, `triage_state` (`"accept"`: issue to fix, `"reject"`: not an
#'   issue, `"untriaged"`), and `triage_comment`, such as the findings exported
#'   by the app.
#' @param max_rows Maximum number of rows shown per table. A longer table is
#'   cut, and the report says so.
#'
#' @return `file`, invisibly.
#' @export
#' @examples
#' findings <- run_nmpk_checks(
#'   adppk_corrupted,
#'   mapping = guess_mapping(names(adppk_corrupted))
#' )
#' file <- tempfile(fileext = ".html")
#' write_check_report(findings, file, dataset = "adppk_corrupted")
write_check_report <- function(findings, file,
                               title = "Dataset check report",
                               dataset = NULL,
                               detail = c("review", "all"),
                               triage = NULL,
                               max_rows = 50) {
  detail <- match.arg(detail)
  run <- list(
    dataset = dataset,
    time = attr(findings, "run_time"),
    study_type = attr(findings, "study_type"),
    thresholds = attr(findings, "thresholds"),
    mapping = attr(findings, "mapping")
  )
  report <- build_check_report(findings, run, title, detail, triage, max_rows)
  htmltools::save_html(report, file)
  invisible(file)
}

#' Findings ordered for review
#'
#' @param findings A findings tibble.
#' @return The row order: checks to review first, most severe first.
#' @noRd
order_findings <- function(findings) {
  order(
    match(findings$status, c("flag", "error", "skip", "pass")),
    match(findings$severity, c("Critical", "High", "Medium")),
    findings$check_id
  )
}

#' Build the check report
#'
#' @param findings The findings tibble, with the check results attached.
#' @param run How the findings were produced, see `export_run_info()`.
#' @param title Title of the report.
#' @param detail `"review"` or `"all"`, see [write_check_report()].
#' @param triage Optional data frame with `check_id`, `triage_state`, and
#'   `triage_comment`.
#' @param max_rows Maximum number of rows shown per table.
#' @return A tag list holding the report.
#' @noRd
build_check_report <- function(findings, run, title = "Dataset check report",
                               detail = "review", triage = NULL,
                               max_rows = 50) {
  tags <- htmltools::tags
  results <- attr(findings, "results")
  findings <- findings[order_findings(findings), ]
  review <- findings$status %in% c("flag", "error")
  decision <- report_decisions(findings$check_id, triage)

  listing <- data.frame(
    Check = findings$check_id,
    Title = findings$title,
    Severity = findings$severity,
    Result = ifelse(
      findings$status == "flag",
      flagged_label(findings$n_flagged, findings$unit), findings$status
    ),
    Finding = findings$message,
    stringsAsFactors = FALSE
  )
  if (!is.null(triage)) {
    listing$Decision <- ifelse(review, decision$state, "")
    listing$Comment <- decision$comment
  }

  detailed <- findings$check_id[review | detail == "all"]
  htmltools::tagList(
    tags$head(
      tags$title(title),
      tags$style(htmltools::HTML(report_css()))
    ),
    tags$div(
      class = "report",
      tags$h1(title),
      tags$p(
        class = "muted",
        paste0(
          sum(review), " of ", nrow(findings), " checks to review",
          if (!is.null(triage)) {
            paste0(
              ", ", sum(decision$state[review] != "to review"),
              " with a decision"
            )
          },
          "."
        )
      ),
      tags$h2("Run information"),
      report_table(export_run_info(run, findings)),
      tags$h2("Checks to review"),
      if (any(review)) {
        report_table(listing[review, setdiff(names(listing), "Title")])
      } else {
        tags$p("No check flagged this dataset.")
      },
      tags$h2(
        if (detail == "all") "Every check in detail" else "Findings in detail"
      ),
      lapply(detailed, function(id) {
        i <- match(id, findings$check_id)
        report_finding(
          results[[id]],
          if (!is.null(triage) && review[i]) decision[i, ], max_rows
        )
      }),
      tags$h2("All checks"),
      report_table(listing[, setdiff(names(listing), c("Decision", "Comment"))])
    )
  )
}

#' Review decisions aligned to a set of checks
#'
#' @param check_id Character vector of check IDs.
#' @param triage Optional data frame with `check_id`, `triage_state`, and
#'   `triage_comment`.
#' @return A data frame with one row per check: `state` (as shown to the
#'   reviewer) and `comment`.
#' @noRd
report_decisions <- function(check_id, triage) {
  labels <- c(
    untriaged = "to review", accept = "issue to fix", reject = "not an issue"
  )
  i <- match(check_id, triage$check_id)
  state <- as.character(triage$triage_state)[i]
  comment <- as.character(triage$triage_comment)[i]
  state[is.na(state) | !state %in% names(labels)] <- "untriaged"
  comment[is.na(comment)] <- ""
  data.frame(
    state = unname(labels[state]), comment = comment, stringsAsFactors = FALSE
  )
}

#' One finding of the report
#'
#' @param result A `pmxdchk_check_result` object.
#' @param decision One row of `report_decisions()`, or `NULL` to leave the
#'   decision out.
#' @param max_rows Maximum number of rows shown per table.
#' @return A tag.
#' @noRd
report_finding <- function(result, decision, max_rows) {
  tags <- htmltools::tags
  records <- result$flagged_records
  if (!is.null(records)) {
    keep <- c(
      "ID", diagnostic_columns(),
      "TIME", "NTIME", "EVID", "MDV", "DV", "AMT", "CMT", "DVID", "OCC"
    )
    records <- cbind(
      row = records$.rowid,
      as.data.frame(records[, intersect(keep, names(records)), drop = FALSE])
    )
  }
  tables <- list(
    "Affected records (row: row number in the dataset)" = records,
    "Subjects" = result$subject_list,
    "Summary" = result$summary_table
  )
  tables <- Filter(function(t) !is.null(t) && nrow(t) > 0, tables)

  tags$div(
    class = "finding",
    tags$h3(result$title),
    tags$p(
      tags$code(result$check_id), " ",
      tags$span(
        class = paste("badge", tolower(result$severity)), result$severity
      ),
      " ",
      tags$span(
        class = paste("badge", result$status),
        if (result$status == "flag") {
          paste(flagged_label(result$n_flagged, result$unit), "flagged")
        } else {
          result$status
        }
      )
    ),
    tags$p(tags$strong(result$message)),
    if (!is.null(decision)) {
      tags$p(
        class = "decision",
        tags$strong("Decision: "), decision$state,
        if (nzchar(decision$comment)) paste0(" \u2014 ", decision$comment)
      )
    },
    tags$p(tags$span(class = "label", "What is checked"), result$rule),
    tags$p(tags$span(class = "label", "What to do"), result$guidance),
    lapply(names(tables), function(name) {
      htmltools::tagList(
        tags$p(class = "label", name),
        report_table(tables[[name]], max_rows)
      )
    })
  )
}

#' A data frame as an HTML table
#'
#' @param data A data frame.
#' @param max_rows Maximum number of rows shown.
#' @return A tag list: the table and, when rows were left out, a note.
#' @noRd
report_table <- function(data, max_rows = Inf) {
  tags <- htmltools::tags
  data <- signif_doubles(as.data.frame(data, check.names = FALSE))
  shown <- data[seq_len(min(nrow(data), max_rows)), , drop = FALSE]
  shown[] <- lapply(shown, function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x
  })
  rows <- lapply(seq_len(nrow(shown)), function(i) {
    tags$tr(lapply(shown, function(column) tags$td(column[[i]])))
  })
  htmltools::tagList(
    tags$table(
      tags$thead(tags$tr(lapply(names(shown), tags$th))),
      tags$tbody(rows)
    ),
    if (nrow(data) > nrow(shown)) {
      tags$p(
        class = "muted",
        sprintf("First %d of %d rows.", nrow(shown), nrow(data))
      )
    }
  )
}

#' Style sheet of the check report
#'
#' @return A character scalar of CSS.
#' @noRd
report_css <- function() {
  paste(
    "body { margin: 0; }",
    ".report { font: 14px/1.5 system-ui, -apple-system, sans-serif;",
    "  color: #1f2933; max-width: 1100px; margin: 0 auto; padding: 24px; }",
    "h1 { font-size: 24px; margin: 0 0 4px; }",
    "h2 { font-size: 18px; margin: 32px 0 8px; padding-bottom: 4px;",
    "  border-bottom: 1px solid #d9dee3; }",
    "h3 { font-size: 15px; margin: 0 0 4px; }",
    "p { margin: 6px 0; }",
    ".muted { color: #66717d; }",
    ".label { display: block; font-size: 11px; font-weight: 600;",
    "  letter-spacing: .04em; text-transform: uppercase; color: #66717d; }",
    ".finding { border: 1px solid #d9dee3; border-radius: 6px;",
    "  padding: 14px 16px; margin: 12px 0; }",
    ".decision { background: #f3f5f7; border-radius: 4px; padding: 6px 10px; }",
    ".badge { display: inline-block; font-size: 12px; padding: 0 8px;",
    "  border-radius: 10px; border: 1px solid #c5ccd3; background: #f3f5f7; }",
    ".badge.critical, .badge.flag, .badge.error { background: #fde8e8;",
    "  border-color: #f5b5b5; color: #8f1d1d; }",
    ".badge.high { background: #fff3d6; border-color: #f0d28a;",
    "  color: #7a5200; }",
    ".badge.pass { background: #e3f5e8; border-color: #a9d9b6;",
    "  color: #1c5c2e; }",
    "table { border-collapse: collapse; width: 100%; margin: 6px 0;",
    "  font-size: 13px; }",
    "th, td { text-align: left; vertical-align: top; padding: 4px 8px;",
    "  border-bottom: 1px solid #e4e8ec; }",
    "th { background: #f3f5f7; font-weight: 600; }",
    "th:first-child, td:first-child { white-space: nowrap; }",
    "code { font-size: 12px; color: #48525c; }",
    "@media print { .report { max-width: none; padding: 0; }",
    "  .finding { break-inside: avoid; } h2 { break-after: avoid; } }",
    sep = "\n"
  )
}
