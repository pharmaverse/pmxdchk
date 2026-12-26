#' Write a check report
#'
#' Writes the findings of [run_nmpk_checks()] to a single HTML file: key figures
#' and the outcome of the checks at a glance, the findings to review, and for
#' each one the rule that was applied, what to do about it, and the affected
#' records and subjects. The report also shows the concentration-time profiles
#' of all subjects with the flagged observations marked, and the profiles of
#' the subjects of each finding. The file needs no other file and no software
#' beyond a web browser; print it from the browser to get a PDF.
#'
#' @param findings The findings returned by [run_nmpk_checks()].
#' @param file Path of the HTML file to write.
#' @param title Title of the report.
#' @param detail Which checks are described in detail: `"review"` for the
#'   checks that flagged or failed, `"all"` for every check that ran. Every
#'   check is listed in the report either way.
#' @param triage Optional data frame of review decisions with the columns
#'   `check_id`, `triage_state` (`"accept"`: issue to fix, `"reject"`: not an
#'   issue, `"untriaged"`), and `triage_comment`, such as the findings exported
#'   by the app.
#' @param subject_triage Optional data frame of decisions made for single
#'   subjects of a finding, with the columns `check_id`, `ID`, and
#'   `triage_state`. A subject without one follows the decision on the
#'   finding.
#' @param max_rows Maximum number of rows shown per table. A longer table is
#'   cut, and the report says so.
#' @param max_subjects Maximum number of subjects whose profile is drawn per
#'   finding.
#' @param plots Whether to include the plots.
#'
#' @return `file`, invisibly.
#' @export
#' @examples
#' findings <- run_nmpk_checks(
#'   adppk_corrupted,
#'   mapping = guess_mapping(names(adppk_corrupted))
#' )
#' file <- tempfile(fileext = ".html")
#' # Without the plots, which take a few seconds to draw.
#' write_check_report(findings, file, plots = FALSE)
write_check_report <- function(findings, file,
                               title = "Dataset check report",
                               detail = c("review", "all"),
                               triage = NULL,
                               subject_triage = NULL,
                               max_rows = 50,
                               max_subjects = 6,
                               plots = TRUE) {
  detail <- match.arg(detail)
  report <- build_check_report(
    findings,
    title = title, detail = detail, triage = triage,
    subject_triage = subject_triage, max_rows = max_rows,
    max_subjects = max_subjects, plots = plots
  )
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
    match(findings$status, c("flag", "error", "skip", "pass", "info")),
    match(findings$severity, c("Critical", "High", "Medium")),
    findings$check_id
  )
}

#' Build the check report
#'
#' @param findings The findings of [run_nmpk_checks()].
#' @param title Title of the report.
#' @param detail `"review"` or `"all"`, see [write_check_report()].
#' @param triage Optional data frame with `check_id`, `triage_state`, and
#'   `triage_comment`.
#' @param subject_triage Optional data frame with `check_id`, `ID`, and
#'   `triage_state`.
#' @param max_rows Maximum number of rows shown per table.
#' @param max_subjects Maximum number of subject profiles per finding.
#' @param plots Whether to include the plots.
#' @return A tag list holding the report.
#' @noRd
build_check_report <- function(findings, title = "Dataset check report",
                               detail = "review", triage = NULL,
                               subject_triage = NULL,
                               max_rows = 50, max_subjects = 6,
                               plots = TRUE) {
  tags <- htmltools::tags
  results <- attr(findings, "results")
  dataset <- attr(findings, "dataset")
  run_info <- export_run_info(findings)
  run_time <- attr(findings, "run_time")
  data <- if (isTRUE(plots)) dataset$data
  if (!all(c("ID", "TIME", "DV", "EVID") %in% names(data))) {
    data <- NULL
  }
  findings <- findings[order_findings(findings), ]
  review <- findings$status %in% c("flag", "error")
  completed <- check_counts(findings)$completed
  decision <- report_decisions(findings$check_id, triage)

  listing <- data.frame(
    Check = findings$check_id,
    Title = findings$title,
    Severity = findings$severity,
    Result = result_label(findings$status, findings$n_flagged, findings$unit),
    Finding = findings$message,
    stringsAsFactors = FALSE
  )
  if (!is.null(triage)) {
    listing$Decision <- ifelse(review, decision$state, "")
    listing$Comment <- decision$comment
  }

  figures <- c(
    report_counts(results),
    "Checks run" = completed,
    "To review" = sum(review),
    if (!is.null(triage)) {
      c("With a decision" = sum(decision$state[review] != "to review"))
    }
  )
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
        paste(
          c(dataset$name, format(run_time, "%Y-%m-%d %H:%M")),
          collapse = " \u00b7 "
        )
      ),
      tags$div(
        class = "tiles",
        lapply(names(figures), function(name) {
          tags$div(
            class = "tile",
            tags$div(
              class = "tile-value", format(figures[[name]], big.mark = ",")
            ),
            tags$div(class = "tile-label", name)
          )
        })
      ),
      report_outcome_bar(findings),
      if (!is.null(data)) {
        report_overview(data, results)
      },
      tags$h2("Checks to review"),
      if (any(review)) {
        report_table(
          listing[review, setdiff(names(listing), "Title")],
          link_first = TRUE
        )
      } else if (completed == 0) {
        tags$p("No checks were completed. See the skip reasons below.")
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
          if (!is.null(triage) && review[i]) decision[i, ],
          max_rows, data, max_subjects,
          subject_triage[subject_triage$check_id %in% id, , drop = FALSE]
        )
      }),
      tags$h2("All checks and summaries"),
      report_table(
        listing[, setdiff(names(listing), c("Decision", "Comment"))]
      ),
      tags$h2("Run information"),
      report_table(run_info)
    )
  )
}

#' Key counts of the dataset
#'
#' @param results A list of `pmxdchk_check_result` objects.
#' @return A named numeric vector (subjects, records, observations, doses), or
#'   `NULL` when the record count check did not run.
#' @noRd
report_counts <- function(results) {
  counts <- results[["CORE-STRUCT-004"]]$summary_table
  if (is.null(counts)) {
    return(NULL)
  }
  labels <- c(
    subjects = "Subjects", records = "Records",
    observations = "Observations", doses = "Doses"
  )
  stats::setNames(counts$value, unname(labels[counts$metric]))
}

#' Outcome of the checks as a proportional bar
#'
#' @param findings A findings tibble.
#' @return A tag: the bar and its legend.
#' @noRd
report_outcome_bar <- function(findings) {
  tags <- htmltools::tags
  flag <- findings$status == "flag"
  counts <- c(
    critical = sum(flag & findings$severity == "Critical"),
    high = sum(flag & findings$severity == "High"),
    medium = sum(flag & findings$severity == "Medium"),
    error = sum(findings$status == "error"),
    pass = sum(findings$status == "pass"),
    skip = sum(findings$status == "skip" & findings$kind == "check")
  )
  labels <- c(
    critical = "flagged, critical", high = "flagged, high",
    medium = "flagged, medium", error = "failed to run",
    pass = "passed", skip = "skipped"
  )
  counts <- counts[counts > 0]
  tags$div(
    class = "outcome",
    tags$div(
      class = "bar",
      lapply(names(counts), function(key) {
        tags$span(
          class = paste("seg", key),
          style = sprintf("flex: %d;", counts[[key]]),
          title = paste(counts[[key]], labels[[key]])
        )
      })
    ),
    tags$div(
      class = "legend",
      lapply(names(counts), function(key) {
        tags$span(
          tags$span(class = paste("dot", key)),
          paste(counts[[key]], labels[[key]])
        )
      })
    )
  )
}

#' A plot as an image embedded in the report
#'
#' @param plot A ggplot, or `NULL`.
#' @param width,height Size of the image in pixels.
#' @param alt Alternative text.
#' @return An `img` tag holding the plot, or `NULL` when there is no plot or it
#'   cannot be drawn.
#' @noRd
report_plot <- function(plot, width, height, alt) {
  if (is.null(plot)) {
    return(NULL)
  }
  tryCatch(
    suppressWarnings(htmltools::plotTag(
      print(plot),
      alt = alt, width = width, height = height, pixelratio = 2,
      suppressSize = "xy",
      attribs = list(class = "plot", style = sprintf("max-width: %dpx;", width))
    )),
    error = function(e) NULL
  )
}

#' Concentration-time profiles of all subjects, for the report
#'
#' @param data A mapped NMPK dataset.
#' @param results A list of `pmxdchk_check_result` objects.
#' @return A tag list, or `NULL` when there is nothing to plot.
#' @noRd
report_overview <- function(data, results) {
  tags <- htmltools::tags
  rows <- unlist(lapply(results, function(r) r$flagged_records[[".rowid"]]))
  plot <- tryCatch(
    plot_population_profile(
      data,
      color_by = "dose",
      flagged = (data[[".rowid"]] %||% seq_len(nrow(data))) %in% rows
    ),
    error = function(e) NULL
  )
  image <- report_plot(
    plot, 860, 400, "Concentration-time profiles of all subjects"
  )
  if (is.null(image)) {
    return(NULL)
  }
  htmltools::tagList(
    tags$h2("Dataset at a glance"),
    image,
    tags$p(
      class = "muted",
      "Concentration against time, one line per subject, coloured by the ",
      "first applicable dose amount. Red circles: observations flagged by a ",
      "check. Log scale; non-positive values are not drawn."
    )
  )
}

#' Profiles of the subjects of a finding, for the report
#'
#' @param result A `pmxdchk_check_result` object.
#' @param data A mapped NMPK dataset, or `NULL`.
#' @param max_subjects Maximum number of subjects drawn.
#' @return A tag list, or `NULL` when a profile does not help or cannot be
#'   drawn.
#' @noRd
report_profiles <- function(result, data, max_subjects) {
  tags <- htmltools::tags
  if (is.null(data) || !finding_has_profile(result)) {
    return(NULL)
  }
  ids <- result$subjects
  shown <- ids[seq_len(min(length(ids), max_subjects))]
  plot <- tryCatch(
    plot_finding_profiles(data, shown, result$flagged_records[[".rowid"]]),
    error = function(e) NULL
  )
  columns <- min(3, length(shown))
  image <- report_plot(
    plot,
    width = 290 * columns, height = 60 + 200 * ceiling(length(shown) / columns),
    alt = paste("Profiles of the subjects of", result$check_id)
  )
  if (is.null(image)) {
    return(NULL)
  }
  htmltools::tagList(
    tags$p(
      class = "label",
      paste0(
        "Profiles of the affected subjects",
        if (length(shown) < length(ids)) {
          sprintf(" (first %d of %d)", length(shown), length(ids))
        }
      )
    ),
    image,
    tags$p(
      class = "muted",
      "Red circle: flagged observation. Red dashed line: flagged dose ",
      "record. Grey dashed line: dose. Log scale; non-positive values are ",
      "not drawn."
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
#' @param data Optional mapped dataset for the subject profiles.
#' @param max_subjects Maximum number of subject profiles.
#' @param subject_triage Decisions made for single subjects of this finding:
#'   a data frame with `ID` and `triage_state`, or `NULL`.
#' @return A tag.
#' @noRd
report_finding <- function(result, decision, max_rows, data = NULL,
                           max_subjects = 6, subject_triage = NULL) {
  tags <- htmltools::tags
  records <- result$flagged_records
  if (!is.null(records)) {
    keep <- c(
      "ID", "DRUGID",
      if (result$check_id == "CORE-TIME-005") "TAD",
      if (result$check_id == "CORE-DOSE-008") "PLANAMT",
      result$detail_columns, review_columns()[1:9]
    )
    records <- cbind(
      row = records$.rowid,
      as.data.frame(records[, intersect(keep, names(records)), drop = FALSE])
    )
  }
  labels <- c(accept = "issue to fix", reject = "not an issue")
  by_subject <- if (!is.null(subject_triage) && nrow(subject_triage) > 0) {
    data.frame(
      ID = subject_triage$ID,
      Decision = unname(labels[subject_triage$triage_state]),
      stringsAsFactors = FALSE
    )
  }
  tables <- list(
    "Decisions made for single subjects (the others follow the finding)" =
      by_subject,
    "Affected records (row: row number in the dataset)" = records,
    "Subjects" = result$subject_list,
    "Summary" = result$summary_table
  )
  tables <- Filter(function(t) !is.null(t) && nrow(t) > 0, tables)

  tags$div(
    class = paste("finding", tolower(result$severity), result$status),
    id = result$check_id,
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
          result_label(result$status, result$n_flagged, result$unit)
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
    report_profiles(result, data, max_subjects),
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
#' @param link_first Whether the cells of the first column link to the part
#'   of the report with that id.
#' @return A tag list: the table and, when rows were left out, a note.
#' @noRd
report_table <- function(data, max_rows = Inf, link_first = FALSE) {
  tags <- htmltools::tags
  data <- signif_doubles(as.data.frame(data, check.names = FALSE))
  shown <- data[seq_len(min(nrow(data), max_rows)), , drop = FALSE]
  shown[] <- lapply(shown, function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x
  })
  rows <- lapply(seq_len(nrow(shown)), function(i) {
    cells <- lapply(shown, function(column) tags$td(column[[i]]))
    if (link_first) {
      id <- shown[[1]][i]
      cells[[1]] <- tags$td(tags$a(href = paste0("#", id), id))
    }
    tags$tr(unname(cells))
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
    "a { color: #0b5cad; text-decoration: none; }",
    ".muted { color: #66717d; }",
    ".label { display: block; font-size: 11px; font-weight: 600;",
    "  letter-spacing: .04em; text-transform: uppercase; color: #66717d; }",
    ".tiles { display: flex; flex-wrap: wrap; gap: 10px; margin: 16px 0; }",
    ".tile { flex: 1 1 110px; box-sizing: border-box; padding: 10px 14px;",
    "  border: 1px solid #d9dee3; border-radius: 6px; }",
    ".tile-value { font-size: 22px; font-weight: 600; }",
    ".tile-label { font-size: 12px; color: #66717d; }",
    ".bar { display: flex; height: 14px; border-radius: 7px;",
    "  overflow: hidden; }",
    ".legend { display: flex; flex-wrap: wrap; gap: 4px 16px;",
    "  margin-top: 6px; font-size: 12px; color: #48525c; }",
    ".dot { display: inline-block; width: 10px; height: 10px;",
    "  border-radius: 5px; margin-right: 5px; }",
    ".critical.seg, .critical.dot, .error.seg, .error.dot {",
    "  background: #d64545; }",
    ".high.seg, .high.dot { background: #e8a33d; }",
    ".medium.seg, .medium.dot { background: #8a97a5; }",
    ".pass.seg, .pass.dot { background: #4caf7d; }",
    ".skip.seg, .skip.dot { background: #d9dee3; }",
    "img.plot { display: block; width: 100%; height: auto; margin: 6px 0; }",
    ".finding { border: 1px solid #d9dee3; border-left: 4px solid #8a97a5;",
    "  border-radius: 6px; padding: 14px 16px; margin: 12px 0; }",
    ".finding.critical.flag, .finding.error { border-left-color: #d64545; }",
    ".finding.high.flag { border-left-color: #e8a33d; }",
    ".finding.pass { border-left-color: #4caf7d; }",
    ".finding.skip { border-left-color: #d9dee3; }",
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
    "  .finding, .tile, img.plot { break-inside: avoid; }",
    "  h2 { break-after: avoid; }",
    "  .seg, .dot, .badge, th { print-color-adjust: exact;",
    "    -webkit-print-color-adjust: exact; } }",
    sep = "\n"
  )
}
