#' Order the columns of a flagged-records table for review
#'
#' Puts the subject, the columns the check added, and the key NONMEM variables
#' first; drops internal bookkeeping columns.
#'
#' @param result A `pmxdchk_check_result` object with flagged records.
#' @return Its flagged records with reordered columns.
#' @noRd
order_record_columns <- function(result) {
  records <- result$flagged_records
  front <- c("ID", result$detail_columns, "STUDYID", review_columns())
  cols <- grep("^\\.", names(records), value = TRUE, invert = TRUE)
  records[, c(intersect(front, cols), setdiff(cols, front)), drop = FALSE]
}

#' Whether a concentration-time profile helps review a finding
#'
#' True for a flagged finding about subjects whose check states that a profile
#' helps.
#'
#' @param result A `pmxdchk_check_result` object.
#' @return A logical scalar.
#' @noRd
finding_has_profile <- function(result) {
  result$status == "flag" && result$profile && length(result$subjects) > 0
}

#' What the result of a check or summary is shown as
#'
#' @param status,n_flagged,unit Columns of a findings tibble.
#' @return A character vector: the count for a flag, `"summary"` for a
#'   summary, otherwise the status.
#' @noRd
result_label <- function(status, n_flagged, unit) {
  ifelse(
    status == "flag", flagged_label(n_flagged, unit),
    ifelse(status == "info", "summary", status)
  )
}

#' Count of flagged items with what was counted
#'
#' @param n Number of flagged items.
#' @param unit What was counted, in the singular (e.g. `"record"`).
#' @return A character vector such as `"3 records"`.
#' @noRd
flagged_label <- function(n, unit) {
  paste0(n, " ", unit, ifelse(n == 1, "", "s"))
}

#' Findings that a re-run left as they were
#'
#' A triage decision carries over to a new run only when the finding it was
#' made on still needs review and reports the same result.
#'
#' @param old,new Findings tibbles of the previous and the new run; `old` may
#'   be `NULL`.
#' @return A character vector of check IDs.
#' @noRd
unchanged_findings <- function(old, new) {
  if (is.null(old)) {
    return(character())
  }
  review <- new$check_id[new$status %in% c("flag", "error")]
  previous <- attr(old, "results")
  current <- attr(new, "results")
  ids <- intersect(review, intersect(names(previous), names(current)))
  # Equal counts and messages can hide different rows or study comparisons.
  ids[vapply(ids, function(id) {
    identical(previous[[id]], current[[id]])
  }, logical(1))]
}

#' Flagged records of every check, as rows of the uploaded dataset
#'
#' @param findings The findings of [run_nmpk_checks()].
#' @return A tibble of character columns: `check_id`, `dataset_row`, the
#'   columns the checks added, then the columns of the dataset as it was
#'   given.
#' @noRd
export_flagged_records <- function(findings) {
  raw <- attr(findings, "dataset")$raw
  results <- attr(findings, "results")
  details <- unique(unlist(lapply(results, function(r) r$detail_columns)))
  rows <- lapply(results, function(r) {
    fr <- r$flagged_records
    if (is.null(fr) || nrow(fr) == 0) {
      return(NULL)
    }
    out <- suppressMessages(dplyr::bind_cols(
      check_id = r$check_id, dataset_row = fr$.rowid,
      fr[, r$detail_columns, drop = FALSE],
      raw[fr$.rowid, , drop = FALSE]
    ))
    out[] <- lapply(out, as.character)
    out
  })
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) {
    empty <- tibble::tibble(check_id = character(), dataset_row = character())
    return(dplyr::bind_cols(empty, lapply(raw[0, ], as.character)))
  }
  dplyr::relocate(
    out, dplyr::any_of(details),
    .after = dplyr::any_of("dataset_row")
  )
}

#' Subject and summary tables of the checks to review
#'
#' @param findings The findings of [run_nmpk_checks()].
#' @return A tibble of character columns: `check_id`, `table` (`"subjects"` or
#'   `"summary"`), then the columns of the tables.
#' @noRd
export_finding_tables <- function(findings) {
  review <- Filter(
    function(r) r$status %in% c("flag", "error"), attr(findings, "results")
  )
  rows <- lapply(review, function(r) {
    tables <- list(subjects = r$subject_list, summary = r$summary_table)
    tables <- Filter(function(t) !is.null(t) && nrow(t) > 0, tables)
    dplyr::bind_rows(lapply(names(tables), function(name) {
      out <- tibble::as_tibble(tables[[name]])
      out[] <- lapply(out, as.character)
      dplyr::bind_cols(check_id = r$check_id, table = name, out)
    }))
  })
  empty <- tibble::tibble(check_id = character(), table = character())
  dplyr::bind_rows(c(list(empty), unname(rows)))
}

#' No decisions by subject
#'
#' @return A data frame with the columns `check_id`, `ID`, and `triage_state`
#'   and no rows.
#' @noRd
no_subject_decisions <- function() {
  data.frame(
    check_id = character(), ID = character(), triage_state = character(),
    stringsAsFactors = FALSE
  )
}

#' Subject decisions that still apply after a re-run
#'
#' A decision made for a subject stays as long as the check still flags and
#' the subject is still among its subjects.
#'
#' @param subject_triage Data frame with `check_id`, `ID`, `triage_state`.
#' @param findings The findings of the new run, or `NULL`.
#' @return The rows of `subject_triage` that still apply.
#' @noRd
current_subject_decisions <- function(subject_triage, findings) {
  results <- attr(findings, "results")
  keep <- vapply(seq_len(nrow(subject_triage)), function(i) {
    result <- results[[subject_triage$check_id[i]]]
    identical(result$status, "flag") &&
      subject_triage$ID[i] %in% result$subjects
  }, logical(1))
  subject_triage[keep, , drop = FALSE]
}

#' The decision that applies to each subject of each finding
#'
#' The list to hand over: for every finding to review, its subjects with the
#' decision made for the subject or, where there is none, the decision on
#' the finding.
#'
#' @param findings The findings of [run_nmpk_checks()].
#' @param triage Optional data frame of decisions on the findings, with
#'   `check_id`, `triage_state`, and `triage_comment`.
#' @param subject_triage Optional data frame of decisions on subjects, with
#'   `check_id`, `ID`, and `triage_state`.
#' @return A tibble with one row per finding and subject: `check_id`, `title`,
#'   `severity`, `ID`, `triage_state`, `decided_for` (`"subject"` or
#'   `"finding"`), and `triage_comment` (the comment on the finding).
#' @noRd
export_subject_decisions <- function(findings, triage = NULL,
                                     subject_triage = NULL) {
  results <- attr(findings, "results")
  review <- findings[findings$status %in% c("flag", "error"), ]
  if (!nrow(review)) {
    return(tibble::tibble(
      check_id = character(), title = character(), severity = character(),
      ID = character(), triage_state = character(), decided_for = character(),
      triage_comment = character()
    ))
  }
  out <- dplyr::bind_rows(lapply(seq_len(nrow(review)), function(i) {
    ids <- results[[review$check_id[i]]]$subjects
    tibble::tibble(
      check_id = rep(review$check_id[i], length(ids)),
      title = rep(review$title[i], length(ids)),
      severity = rep(review$severity[i], length(ids)),
      ID = as.character(ids)
    )
  }))
  on_finding <- match(out$check_id, triage$check_id)
  state <- as.character(triage$triage_state)[on_finding]
  state[is.na(state)] <- "untriaged"
  comment <- as.character(triage$triage_comment)[on_finding]
  comment[is.na(comment)] <- ""
  own <- as.character(subject_triage$triage_state)[match(
    paste(out$check_id, out$ID),
    paste(subject_triage$check_id, subject_triage$ID)
  )]
  out$triage_state <- ifelse(is.na(own), state, own)
  out$decided_for <- ifelse(is.na(own), "finding", "subject")
  out$triage_comment <- comment
  out
}

#' Count completed checks separately from unavailable or failed checks
#'
#' @param findings The findings of [run_nmpk_checks()].
#' @return Counts for the app, report and run information.
#' @noRd
check_counts <- function(findings) {
  status <- findings$status[findings$kind == "check"]
  list(
    completed = sum(status %in% c("pass", "flag")),
    flagged = sum(status == "flag"),
    skipped = sum(status == "skip"),
    failed = sum(status == "error"),
    summary_errors = sum(
      findings$kind == "summary" & findings$status == "error"
    )
  )
}

#' How a set of findings was produced
#'
#' @param findings The findings of [run_nmpk_checks()].
#' @return A tibble with columns `item` and `value`: the dataset, the time of
#'   the run, the package version, the inferred study type, the number of
#'   checks, the thresholds, the variable mapping, and the covariates. An
#'   item that is not known is left out.
#' @noRd
export_run_info <- function(findings) {
  dataset <- attr(findings, "dataset")
  counts <- check_counts(findings)
  study_type <- attr(findings, "study_type")
  version <- tryCatch(
    as.character(getNamespaceVersion("pmxdchk")),
    error = function(e) NA_character_
  )
  prefixed <- function(x, prefix) {
    stats::setNames(
      vapply(x, format, character(1)), paste(prefix, names(x))[seq_along(x)]
    )
  }
  info <- c(
    "dataset" = dataset$name,
    "run time" = format(attr(findings, "run_time"), "%Y-%m-%d %H:%M:%S %Z"),
    "pmxdchk version" = version,
    "study type" = if (!is.null(study_type)) {
      paste(study_type, collapse = ", ")
    },
    "checks run" = counts$completed,
    "checks flagged" = counts$flagged,
    "checks skipped" = counts$skipped,
    "checks failed" = counts$failed,
    "summaries failed" = counts$summary_errors,
    "checks to review" = sum(findings$status %in% c("flag", "error")),
    if ("EVID" %in% dataset$derived) {
      c("derived: EVID" = "From mutually exclusive AMT and DV rows")
    },
    if (!is.null(dataset$pk_ytype)) {
      c("PK YTYPE" = as.character(dataset$pk_ytype))
    },
    if (!is.null(dataset$dv_scale)) c("input DV scale" = dataset$dv_scale),
    if ("MDV" %in% dataset$derived) {
      c("derived: MDV" = "From EVID: 0 for observations, 1 otherwise")
    },
    prefixed(attr(findings, "thresholds"), "threshold:"),
    prefixed(dataset$mapping, "mapping:"),
    prefixed(
      lapply(dataset$covariates, paste, collapse = ", "), "covariates:"
    )
  )
  tibble::tibble(item = names(info), value = unname(info))
}

#' Rows of the findings list
#'
#' @param df Findings tibble (one row per check).
#' @param states Named character vector of triage states by check ID.
#' @return A data frame with the display columns of the findings list.
#' @noRd
findings_list <- function(df, states) {
  needs_review <- df$status %in% c("flag", "error")
  state <- ifelse(
    df$check_id %in% names(states), states[df$check_id], "untriaged"
  )
  labels <- c(
    untriaged = "to review", accept = "issue to fix", reject = "not an issue"
  )
  data.frame(
    check = sprintf(
      paste0(
        "<span class=\"fw-medium\">%s</span><br>",
        "<small class=\"text-muted\">%s</small>"
      ),
      df$title, df$check_id
    ),
    severity = ifelse(df$kind == "summary", "", df$severity),
    result = result_label(df$status, df$n_flagged, df$unit),
    triage = ifelse(needs_review, unname(labels[state]), ""),
    status = df$status,
    stringsAsFactors = FALSE
  )
}

#' Findings review module UI
#'
#' The main workspace: the list of findings on the left; on the right, for the
#' selected finding, the triage decision, the rule and guidance, the profile of
#' each affected subject, and the affected records.
#'
#' @param id Module id.
#' @param assistant Optional review provider.
#' @return A UI definition.
#' @noRd
mod_findings_ui <- function(id, assistant = NULL) {
  ns <- NS(id)
  tagList(
    # Scrolls the list of findings, not the page, to the row asked for.
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('pmxdchk-show-row', function(x) {
        var row = document.querySelectorAll('#' + x.id + ' tbody tr')[x.row];
        var box = row && row.closest('.dataTables_scrollBody');
        if (!box) return;
        var r = row.getBoundingClientRect(), b = box.getBoundingClientRect();
        if (r.top < b.top) box.scrollTop -= b.top - r.top;
        if (r.bottom > b.bottom) box.scrollTop += r.bottom - b.bottom;
      });"
    )),
    uiOutput(ns("notice")),
    conditionalPanel(
      "output.has_results", ns = ns,
      bslib::layout_columns(
        col_widths = bslib::breakpoints(lg = c(5, 7)),
        fill = FALSE,
        bslib::card(
          bslib::card_header("Findings"),
          uiOutput(ns("progress")),
          radioButtons(
            ns("show"), NULL,
            choices = c(
              "Findings" = "review", "Skipped" = "skipped", "All" = "all"
            ),
            inline = TRUE
          ),
          div(class = "findings-list", DT::DTOutput(ns("table"), fill = FALSE)),
          bslib::card_footer(
            class = "d-flex flex-wrap gap-2",
            downloadButton(
              ns("dl_findings"), "Findings with triage (CSV)",
              class = "btn-sm btn-outline-secondary"
            ),
            downloadButton(
              ns("dl_flagged"), "Flagged records (CSV)",
              class = "btn-sm btn-outline-secondary"
            ),
            downloadButton(
              ns("dl_subjects"), "Decisions by subject (CSV)",
              class = "btn-sm btn-outline-secondary"
            ),
            downloadButton(
              ns("dl_tables"), "Subject and summary tables (CSV)",
              class = "btn-sm btn-outline-secondary"
            ),
            downloadButton(
              ns("dl_run"), "Run information (CSV)",
              class = "btn-sm btn-outline-secondary"
            )
          )
        ),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Finding detail"),
          uiOutput(ns("detail_head")),
          conditionalPanel(
            "output.needs_triage", ns = ns,
            div(
              class = "decision",
              div(
                class = paste(
                  "d-flex flex-wrap justify-content-between",
                  "align-items-start gap-1"
                ),
                radioButtons(
                  ns("state"), "Your decision",
                  choices = c(
                    "To review" = "untriaged", "Issue to fix" = "accept",
                    "Not an issue" = "reject"
                  ),
                  inline = TRUE
                ),
                conditionalPanel(
                  "output.has_next", ns = ns,
                  actionButton(
                    ns("next_finding"), "Next unreviewed",
                    class = "btn-primary btn-sm", icon = icon("arrow-down")
                  )
                )
              ),
              textInput(
                ns("comment"), NULL, width = "100%",
                placeholder = "Comment (optional), saved as you type"
              )
            )
          ),
          if (identical(assistant$mode, "model")) {
            assistant$finding_ui(ns("assistant"), assistant)
          } else if (!is.null(assistant)) {
            mod_assistant_ui(ns("assistant"), assistant)
          },
          uiOutput(ns("detail_body"))
        )
      )
    )
  )
}

#' Findings review module server
#'
#' @param id Module id.
#' @param results_r A reactive returning the findings of [run_nmpk_checks()],
#'   or `NULL` when no dataset has been checked.
#' @param assistant Optional review provider.
#' @param enabled Reactive permission for the current dataset and run.
#' @return A list of three reactives: `to_profiles` changes to
#'   `list(check_id, subject, time)` each time the user asks to open the profile
#'   browser from a finding; `triage` returns the decisions on the findings as
#'   a data frame with `check_id`, `triage_state`, and `triage_comment`;
#'   `subject_triage` returns the decisions made for single subjects, with
#'   `check_id`, `ID`, and `triage_state`.
#' @noRd
mod_findings_server <- function(id, results_r, assistant = NULL,
                                enabled = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    states <- reactiveVal(character())
    comments <- reactiveVal(character())
    subject_states <- reactiveVal(no_subject_decisions())
    selected <- reactiveVal(NULL)
    to_profiles <- reactiveVal(NULL)
    previous <- reactiveVal(NULL)

    # A re-run keeps the decisions on findings it did not change, the comments
    # on every finding still to review, and the decisions on subjects a check
    # still flags. Another dataset clears them all. The finding shown stays if
    # it is still to review; otherwise the first one to review is opened.
    observeEvent(results_r(), {
      res <- results_r()
      review <- res$check_id[res$status %in% c("flag", "error")]
      keep <- unchanged_findings(previous(), res)
      open <- intersect(selected(), review)
      if (length(open) == 0 && length(review) > 0) {
        open <- review[order_findings(res[res$check_id %in% review, ])][1]
      }
      selected(if (length(open) > 0) open)
      states(states()[names(states()) %in% keep])
      comments(comments()[names(comments()) %in% review])
      subject_states(current_subject_decisions(subject_states(), res))
      previous(res)
    }, ignoreNULL = FALSE, priority = 10)

    output$notice <- renderUI({
      if (is.null(results_r())) {
        ui_notice("Run checks on the Data tab to see the findings.")
      }
    })

    output$has_results <- reactive(!is.null(results_r()))
    outputOptions(output, "has_results", suspendWhenHidden = FALSE)

    # Flag-first, most severe first.
    findings <- reactive({
      req(results_r())
      df <- results_r()
      df[order_findings(df), ]
    })

    listed <- reactive({
      df <- findings()
      if (identical(input$show, "skipped")) {
        return(df[df$status == "skip" & df$kind == "check", ])
      }
      if (identical(input$show, "all")) {
        return(df)
      }
      df[df$status %in% c("flag", "error"), ]
    })

    observeEvent(findings(), {
      df <- findings()
      n_review <- sum(df$status %in% c("flag", "error"))
      updateRadioButtons(
        session, "show",
        choiceNames = c(
          sprintf("Findings (%d)", n_review),
          sprintf("Skipped (%d)", check_counts(df)$skipped),
          sprintf("All (%d)", nrow(df))
        ),
        choiceValues = c("review", "skipped", "all"),
        selected = "review", inline = TRUE
      )
    })

    output$progress <- renderUI({
      df <- findings()
      review <- df[df$status %in% c("flag", "error"), ]
      if (nrow(review) == 0) {
        counts <- check_counts(df)
        return(ui_notice(
          sprintf(
            "%d checks passed, %d skipped.", counts$completed, counts$skipped
          ),
          if (counts$completed > 0) "success" else "warning"
        ))
      }
      done <- sum(states()[review$check_id] %in% c("accept", "reject"))
      n_sev <- function(s) sum(review$severity == s)
      div(
        class = "mb-3",
        div(
          class = "d-flex flex-wrap align-items-center gap-1 mb-2",
          ui_badge(paste0(n_sev("Critical"), " Critical"), "danger"),
          ui_badge(paste0(n_sev("High"), " High"), "warning"),
          ui_badge(paste0(n_sev("Medium"), " Medium"), "secondary"),
          tags$span(
            class = "ms-auto text-body-secondary small",
            sprintf("%d of %d triaged", done, nrow(review))
          )
        ),
        div(
          class = "progress", style = "height: 6px;", role = "progressbar",
          `aria-label` = "Findings triaged", `aria-valuenow` = done,
          `aria-valuemin` = 0, `aria-valuemax` = nrow(review),
          div(
            class = "progress-bar bg-success",
            style = sprintf("width: %.0f%%;", 100 * done / nrow(review))
          )
        )
      )
    })

    output$table <- DT::renderDT({
      df <- listed()
      DT::datatable(
        findings_list(df, isolate(states())),
        colnames = c("Check", "Severity", "Result", "Triage", "status"),
        escape = -1,
        selection = list(
          mode = "single",
          selected = which(df$check_id %in% isolate(selected()))
        ),
        class = "compact hover",
        options = list(
          paging = FALSE, scrollY = "60vh", scrollCollapse = TRUE, dom = "t",
          ordering = FALSE,
          columnDefs = list(
            list(className = "text-nowrap", targets = 1:3),
            list(render = severity_renderer(), targets = 1),
            list(
              render = pill_renderer(
                c(flag = "danger", error = "danger", pass = "success"),
                key_column = 4
              ),
              targets = 2
            ),
            list(
              render = pill_renderer(
                c("issue to fix" = "warning", "not an issue" = "success")
              ),
              targets = 3
            ),
            list(visible = FALSE, targets = 4)
          )
        ),
        rownames = FALSE
      )
    })
    proxy <- DT::dataTableProxy("table")

    # Refresh the triage column in place so the list keeps its scroll position.
    observeEvent(states(), {
      req(results_r())
      DT::replaceData(
        proxy, findings_list(listed(), states()),
        resetPaging = FALSE, clearSelection = "none", rownames = FALSE
      )
    }, ignoreInit = TRUE)

    # Open the first available row when changing to a disjoint view.
    observeEvent(listed(), {
      ids <- listed()$check_id
      if (!length(intersect(selected(), ids))) {
        selected(if (length(ids)) ids[1])
      }
    }, priority = 5)

    observeEvent(input$table_rows_selected, {
      i <- input$table_rows_selected
      req(length(i) == 1, i %in% seq_len(nrow(listed())))
      selected(listed()$check_id[i])
    })

    next_unreviewed <- reactive({
      if (is.null(results_r()) || is.null(selected())) {
        return(NULL)
      }
      df <- listed()
      current <- match(selected(), df$check_id)
      pending <- which(
        df$status %in% c("flag", "error") & df$check_id != selected() &
          !states()[df$check_id] %in% c("accept", "reject")
      )
      if (!length(pending) || is.na(current)) {
        return(NULL)
      }
      later <- pending[pending > current]
      if (length(later)) later[1] else pending[1]
    })
    output$has_next <- function(...) !is.null(next_unreviewed())
    outputOptions(output, "has_next", suspendWhenHidden = FALSE)

    observeEvent(input$next_finding, {
      i <- req(next_unreviewed())
      selected(listed()$check_id[i])
      DT::selectRows(proxy, i)
      session$sendCustomMessage(
        "pmxdchk-show-row", list(id = ns("table"), row = i - 1)
      )
    })

    selected_result <- reactive({
      req(selected())
      attr(results_r(), "results")[[selected()]]
    })

    output$needs_triage <- function(...) {
      !is.null(results_r()) && !is.null(selected()) &&
        selected_result()$status %in% c("flag", "error")
    }
    outputOptions(output, "needs_triage", suspendWhenHidden = FALSE)

    # Also after a re-run, which can drop the decision on the finding shown.
    observeEvent(list(selected(), results_r()), {
      id <- req(selected())
      state <- if (id %in% names(states())) states()[[id]] else "untriaged"
      comment <- if (id %in% names(comments())) comments()[[id]] else ""
      updateRadioButtons(session, "state", selected = state)
      updateTextInput(session, "comment", value = comment)
    })

    observeEvent(input$state, {
      req(selected(), selected_result()$status %in% c("flag", "error"))
      s <- states()
      s[[selected()]] <- input$state
      states(s)
    }, ignoreInit = TRUE)
    observeEvent(input$comment, {
      req(selected(), selected_result()$status %in% c("flag", "error"))
      cm <- comments()
      cm[[selected()]] <- input$comment
      comments(cm)
    }, ignoreInit = TRUE)

    if (!is.null(assistant)) {
      append_query <- function(id, query) {
        req(identical(id, selected()), selected_result()$status == "flag")
        cm <- comments()
        old <- if (id %in% names(cm)) cm[[id]] else ""
        if (!grepl(query, old, fixed = TRUE)) {
          cm[[id]] <- paste(c(if (nzchar(old)) old, query), collapse = " ")
          comments(cm)
          updateTextInput(session, "comment", value = cm[[id]])
        }
      }
      review_server <- if (identical(assistant$mode, "model")) {
        assistant$finding_server
      } else {
        mod_assistant_server
      }
      review_server(
        "assistant", assistant, results_r, selected, enabled, append_query
      )
    }

    output$detail_head <- renderUI({
      if (is.null(results_r()) || is.null(selected())) {
        return(ui_notice(
          paste(
            "Select a finding on the left to see what was checked, the",
            "affected records and subjects, and what to do about it."
          ),
          "secondary"
        ))
      }
      r <- selected_result()
      tagList(
        tags$h5(class = "mb-2", r$title),
        div(
          class = "d-flex flex-wrap align-items-center gap-1 mb-3",
          if (r$kind != "summary") {
            ui_badge(r$severity, severity_type(r$severity))
          },
          switch(r$status,
            flag = ui_badge(
              paste(flagged_label(r$n_flagged, r$unit), "flagged"), "danger"
            ),
            pass = ui_badge("pass", "success"),
            info = ui_badge("summary", "info"),
            ui_badge(r$status, "secondary")
          ),
          tags$code(class = "text-body-secondary ms-1", r$check_id)
        ),
        tags$p(class = "fw-medium", r$message)
      )
    })

    affected <- reactive(selected_result()$subjects)

    output$detail_body <- renderUI({
      req(results_r(), selected())
      r <- selected_result()
      own <- length(affected()) == 1 &&
        selected() %in% subject_states()$check_id
      tables <- list(
        records = list("Affected records", r$flagged_records),
        summary = list("Summary", r$summary_table),
        subjects = list("Subjects", r$subject_list)
      )
      tables <- Filter(function(t) !is.null(t[[2]]) && nrow(t[[2]]) > 0, tables)
      tagList(
        div(class = "detail-label", "What is checked"),
        tags$p(r$rule),
        if (r$status == "flag") {
          tagList(
            div(class = "detail-label", "What to do"),
            tags$p(r$guidance)
          )
        },
        # A subject is chosen to see its profile or to decide on it: with one
        # subject and no profile there is nothing to choose.
        if (finding_has_profile(r) || length(affected()) > 1 || own) {
          tagList(
            div(
              class = "toolbar mt-3 mb-2",
              selectInput(
                ns("subject"),
                sprintf("Affected subject (%d)", length(affected())),
                choices = affected(), selectize = FALSE, width = "220px"
              ),
              if (length(affected()) > 1) {
                div(
                  class = "btn-group",
                  actionButton(
                    ns("prev_subject"), "Previous",
                    icon = icon("chevron-left"),
                    class = "btn-outline-secondary"
                  ),
                  actionButton(
                    ns("next_subject"), "Next", icon = icon("chevron-right"),
                    class = "btn-outline-secondary"
                  )
                )
              },
              if (finding_has_profile(r)) {
                actionLink(
                  ns("to_profiles"), "Open in Profiles",
                  icon = icon("arrow-up-right-from-square"),
                  class = "ms-auto pb-2"
                )
              }
            ),
            # A re-run may have reduced a group with overrides to one subject.
            if (length(affected()) > 1 || own) {
              div(
                class = "d-flex flex-wrap align-items-center gap-2 mb-2",
                uiOutput(ns("subject_decision"), inline = TRUE),
                div(
                  class = "btn-group btn-group-sm ms-auto",
                  actionButton(
                    ns("subject_accept"), "Issue to fix",
                    class = "btn-outline-secondary"
                  ),
                  actionButton(
                    ns("subject_reject"), "Not an issue",
                    class = "btn-outline-secondary"
                  ),
                  actionButton(
                    ns("subject_clear"), "Same as the finding",
                    class = "btn-outline-secondary"
                  )
                )
              )
            },
            if (finding_has_profile(r)) {
              plotOutput(ns("plot"), height = "340px")
            } else {
              tableOutput(ns("subject_rows"))
            }
          )
        },
        lapply(names(tables), function(key) {
          tagList(
            div(class = "detail-label mt-3", tables[[key]][[1]]),
            DT::DTOutput(ns(paste0("tbl_", key)), fill = FALSE)
          )
        })
      )
    })

    step_subject <- function(by) {
      ids <- affected()
      i <- match(input$subject, ids) + by
      if (!is.na(i) && i >= 1 && i <= length(ids)) {
        updateSelectInput(session, "subject", selected = ids[i])
      }
    }
    observeEvent(input$prev_subject, step_subject(-1))
    observeEvent(input$next_subject, step_subject(1))

    # A decision of its own for the subject shown; without one the subject
    # follows the decision on the finding.
    decide_subject <- function(state) {
      req(selected(), input$subject %in% affected())
      st <- subject_states()
      st <- st[!(st$check_id == selected() & st$ID == input$subject), ]
      if (!is.null(state)) {
        st <- rbind(st, data.frame(
          check_id = selected(), ID = input$subject, triage_state = state,
          stringsAsFactors = FALSE
        ))
      }
      subject_states(st)
    }
    observeEvent(input$subject_accept, decide_subject("accept"))
    observeEvent(input$subject_reject, decide_subject("reject"))
    observeEvent(input$subject_clear, decide_subject(NULL))

    output$subject_decision <- renderUI({
      req(selected(), input$subject %in% affected())
      st <- subject_states()
      st <- st[st$check_id == selected(), ]
      own <- st$triage_state[st$ID == input$subject]
      labels <- c(accept = "issue to fix", reject = "not an issue")
      tagList(
        tags$span(class = "text-body-secondary", "This subject:"),
        if (length(own) == 0) {
          ui_badge("same as the finding")
        } else {
          ui_badge(
            labels[[own]], if (own == "accept") "warning" else "success"
          )
        },
        tags$span(
          class = "text-body-secondary small",
          sprintf(
            "%d of %d subjects with a decision of their own",
            nrow(st), length(affected())
          )
        )
      )
    })

    output$plot <- renderPlot({
      r <- selected_result()
      req(input$subject %in% affected())
      d <- add_review_columns(attr(results_r(), "dataset")$data)
      sub <- d[as.character(d$ID) %in% input$subject, , drop = FALSE]
      sub$flagged <- sub$.rowid %in% r$flagged_records[[".rowid"]]
      p <- plot_subject_profile(sub, input$subject)
      validate(need(!is.null(p), "This subject has no observations to plot."))
      p
    }, res = 96)

    # Without a profile, what the check found for the subject shown.
    output$subject_rows <- renderTable({
      r <- selected_result()
      req(input$subject %in% affected())
      rows <- if (is.null(r$flagged_records)) {
        r$summary_table
      } else {
        order_record_columns(r)
      }
      req("ID" %in% names(rows))
      rows <- rows[as.character(rows$ID) %in% input$subject, , drop = FALSE]
      req(nrow(rows) > 0)
      rows[] <- lapply(signif_doubles(rows), as.character)
      rows
    }, spacing = "s", na = "")

    detail_table <- function(get) {
      DT::renderDT({
        data <- get(selected_result())
        req(!is.null(data), nrow(data) > 0)
        DT::datatable(
          signif_doubles(data),
          class = "compact nowrap",
          options = list(
            pageLength = 10, scrollX = TRUE, dom = "tp",
            columnDefs = list(
              list(targets = "_all", render = small_number_renderer())
            )
          ),
          rownames = FALSE
        )
      })
    }
    output$tbl_records <- detail_table(function(r) {
      if (!is.null(r$flagged_records)) order_record_columns(r)
    })
    output$tbl_summary <- detail_table(function(r) r$summary_table)
    output$tbl_subjects <- detail_table(function(r) r$subject_list)

    observeEvent(input$to_profiles, {
      to_profiles(list(
        check_id = selected(), subject = input$subject, time = Sys.time()
      ))
    })

    export <- reactive({
      df <- findings()
      lookup <- function(x, default) {
        ifelse(df$check_id %in% names(x), x[df$check_id], default)
      }
      df$triage_state <- unname(lookup(states(), "untriaged"))
      df$triage_comment <- unname(lookup(comments(), ""))
      df
    })

    output$dl_findings <- downloadHandler(
      filename = function() "pmxdchk_findings.csv",
      content = function(file) readr::write_csv(export(), file)
    )
    output$dl_flagged <- downloadHandler(
      filename = function() "pmxdchk_flagged_records.csv",
      content = function(file) {
        readr::write_csv(export_flagged_records(results_r()), file, na = "")
      }
    )
    output$dl_tables <- downloadHandler(
      filename = function() "pmxdchk_subject_and_summary_tables.csv",
      content = function(file) {
        readr::write_csv(export_finding_tables(results_r()), file, na = "")
      }
    )
    output$dl_run <- downloadHandler(
      filename = function() "pmxdchk_run_information.csv",
      content = function(file) {
        readr::write_csv(export_run_info(results_r()), file)
      }
    )
    triage <- reactive(
      export()[, c("check_id", "triage_state", "triage_comment")]
    )
    output$dl_subjects <- downloadHandler(
      filename = function() "pmxdchk_decisions_by_subject.csv",
      content = function(file) {
        readr::write_csv(
          export_subject_decisions(results_r(), triage(), subject_states()),
          file
        )
      }
    )

    list(
      to_profiles = reactive(to_profiles()),
      triage = triage,
      subject_triage = reactive(subject_states())
    )
  })
}
