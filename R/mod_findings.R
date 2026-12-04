#' Columns that checks add to their flagged records
#'
#' @return A character vector of column names.
#' @noRd
diagnostic_columns <- function() {
  c(
    "issue", "duplicate_type", "pct_of_cmax", "time_difference",
    "dose_normalized_dv"
  )
}

#' Order the columns of a flagged-records table for review
#'
#' Puts the subject, the diagnostic columns added by checks, and the key NONMEM
#' variables first; drops internal bookkeeping columns.
#'
#' @param records A data frame of flagged records.
#' @return The data frame with reordered columns.
#' @noRd
order_record_columns <- function(records) {
  front <- c(
    "ID", diagnostic_columns(),
    "STUDYID", "TIME", "NTIME", "EVID", "MDV", "DV", "AMT",
    "CMT", "DVID", "OCC", "RATE", "DUR", "SS", "ADDL", "II"
  )
  cols <- grep("^\\.", names(records), value = TRUE, invert = TRUE)
  records[, c(intersect(front, cols), setdiff(cols, front)), drop = FALSE]
}

#' Whether a concentration-time profile helps review a finding
#'
#' True for findings that point at individual records, and for subject-level
#' findings about dosing or observations.
#'
#' @param result A `pmxdchk_check_result` object.
#' @return A logical scalar.
#' @noRd
finding_has_profile <- function(result) {
  pk_domain <- result$domain %in% c("dosing", "observations")
  result$status == "flag" && length(result_subject_ids(result)) > 0 &&
    (!is.null(result$flagged_records) || pk_domain)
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
  key <- function(df, ids) {
    i <- match(ids, df$check_id)
    paste(df$status[i], df$n_flagged[i], df$message[i], sep = "\r")
  }
  review <- new$check_id[new$status %in% c("flag", "error")]
  ids <- intersect(review, old$check_id)
  ids[key(old, ids) == key(new, ids)]
}

#' Flagged records of every check, as rows of the uploaded dataset
#'
#' @param results A list of `pmxdchk_check_result` objects.
#' @param raw The dataset as it was uploaded, before variable mapping.
#' @return A tibble of character columns: `check_id`, `dataset_row`, the
#'   diagnostic columns added by the checks, then the columns of `raw`.
#' @noRd
export_flagged_records <- function(results, raw) {
  rows <- lapply(results, function(r) {
    fr <- r$flagged_records
    if (is.null(fr) || nrow(fr) == 0) {
      return(NULL)
    }
    out <- suppressMessages(dplyr::bind_cols(
      check_id = r$check_id, dataset_row = fr$.rowid,
      fr[, intersect(names(fr), diagnostic_columns()), drop = FALSE],
      raw[fr$.rowid, , drop = FALSE]
    ))
    out[] <- lapply(out, as.character)
    out
  })
  dplyr::relocate(
    dplyr::bind_rows(rows), dplyr::any_of(diagnostic_columns()),
    .after = dplyr::any_of("dataset_row")
  )
}

#' Subject and summary tables of the checks to review
#'
#' @param results A list of `pmxdchk_check_result` objects.
#' @return A tibble of character columns: `check_id`, `table` (`"subjects"` or
#'   `"summary"`), then the columns of the tables.
#' @noRd
export_finding_tables <- function(results) {
  review <- Filter(function(r) r$status %in% c("flag", "error"), results)
  dplyr::bind_rows(lapply(review, function(r) {
    tables <- list(subjects = r$subject_list, summary = r$summary_table)
    tables <- Filter(function(t) !is.null(t) && nrow(t) > 0, tables)
    dplyr::bind_rows(lapply(names(tables), function(name) {
      out <- tibble::as_tibble(tables[[name]])
      out[] <- lapply(out, as.character)
      dplyr::bind_cols(check_id = r$check_id, table = name, out)
    }))
  }))
}

#' How a set of findings was produced
#'
#' @param run A list with `dataset`, `time`, `study_type`, `thresholds`, and
#'   `mapping`; an element that is `NULL` is left out.
#' @param findings The findings tibble of that run.
#' @return A tibble with columns `item` and `value`.
#' @noRd
export_run_info <- function(run, findings) {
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
    "dataset" = run$dataset,
    "run time" = format(run$time, "%Y-%m-%d %H:%M:%S %Z"),
    "pmxdchk version" = version,
    "study type" = if (!is.null(run$study_type)) {
      paste(run$study_type, collapse = ", ")
    },
    "checks run" = nrow(findings),
    "checks to review" = sum(findings$status %in% c("flag", "error")),
    prefixed(run$thresholds, "threshold:"),
    prefixed(run$mapping, "mapping:")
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
    severity = df$severity,
    result = ifelse(
      df$status == "flag", flagged_label(df$n_flagged, df$unit), df$status
    ),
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
#' @return A UI definition.
#' @noRd
mod_findings_ui <- function(id) {
  ns <- NS(id)
  tagList(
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
            choices = c("To review" = "review", "All" = "all"), inline = TRUE
          ),
          DT::DTOutput(ns("table"), fill = FALSE),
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
                class = "d-flex justify-content-between align-items-start",
                radioButtons(
                  ns("state"), "Your decision",
                  choices = c(
                    "To review" = "untriaged", "Issue to fix" = "accept",
                    "Not an issue" = "reject"
                  ),
                  inline = TRUE
                ),
                actionButton(
                  ns("next_finding"), "Next finding",
                  class = "btn-primary btn-sm", icon = icon("arrow-down")
                )
              ),
              textInput(
                ns("comment"), NULL, width = "100%",
                placeholder = "Comment (optional), saved as you type"
              )
            )
          ),
          uiOutput(ns("detail_body"))
        )
      )
    )
  )
}

#' Findings review module server
#'
#' @param id Module id.
#' @param data_r A reactive returning the mapped dataset.
#' @param results_r A reactive returning the findings tibble from
#'   [run_nmpk_checks()] (with check results attached), or `NULL` when no
#'   dataset has been checked.
#' @param raw_r A reactive returning the dataset as it was uploaded; the
#'   flagged records are exported with its columns.
#' @param run_r A reactive returning how the findings were produced, see
#'   `export_run_info()`.
#' @return A list of two reactives: `to_profiles` changes to
#'   `list(check_id, subject, time)` each time the user asks to open the profile
#'   browser from a finding; `triage` returns the review decisions as a data
#'   frame with `check_id`, `triage_state`, and `triage_comment`.
#' @noRd
mod_findings_server <- function(id, data_r, results_r, raw_r = data_r,
                                run_r = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    states <- reactiveVal(character())
    comments <- reactiveVal(character())
    selected <- reactiveVal(NULL)
    to_profiles <- reactiveVal(NULL)
    previous <- reactiveVal(NULL)

    # A re-run keeps the decisions on findings it did not change, and the
    # comments on every finding still to review. Another dataset clears both.
    observeEvent(results_r(), {
      res <- results_r()
      review <- res$check_id[res$status %in% c("flag", "error")]
      keep <- unchanged_findings(previous(), res)
      selected(NULL)
      states(states()[names(states()) %in% keep])
      comments(comments()[names(comments()) %in% review])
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
          sprintf("To review (%d)", n_review),
          sprintf(
            "All checks (%d): %d passed, %d skipped",
            nrow(df), sum(df$status == "pass"), sum(df$status == "skip")
          )
        ),
        choiceValues = c("review", "all"),
        selected = "review", inline = TRUE
      )
    })

    output$progress <- renderUI({
      df <- findings()
      review <- df[df$status %in% c("flag", "error"), ]
      if (nrow(review) == 0) {
        return(ui_notice("No check flagged this dataset.", "success"))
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
          class = "progress", style = "height: 6px;",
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
          selected = match(isolate(selected()), df$check_id)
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

    observeEvent(input$table_rows_selected, {
      selected(listed()$check_id[input$table_rows_selected])
    })

    observeEvent(input$next_finding, {
      i <- match(selected(), listed()$check_id)
      if (!is.na(i) && i < nrow(listed())) {
        DT::selectRows(proxy, i + 1)
      }
    })

    selected_result <- reactive({
      req(selected())
      attr(results_r(), "results")[[selected()]]
    })

    output$needs_triage <- reactive({
      !is.null(results_r()) && !is.null(selected()) &&
        selected_result()$status %in% c("flag", "error")
    })
    outputOptions(output, "needs_triage", suspendWhenHidden = FALSE)

    observeEvent(selected(), {
      id <- selected()
      state <- if (id %in% names(states())) states()[[id]] else "untriaged"
      comment <- if (id %in% names(comments())) comments()[[id]] else ""
      updateRadioButtons(session, "state", selected = state)
      updateTextInput(session, "comment", value = comment)
    })

    observeEvent(input$state, {
      req(selected())
      s <- states()
      s[[selected()]] <- input$state
      states(s)
    }, ignoreInit = TRUE)
    observeEvent(input$comment, {
      req(selected())
      cm <- comments()
      cm[[selected()]] <- input$comment
      comments(cm)
    }, ignoreInit = TRUE)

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
          ui_badge(r$severity, severity_type(r$severity)),
          switch(r$status,
            flag = ui_badge(
              paste(flagged_label(r$n_flagged, r$unit), "flagged"), "danger"
            ),
            pass = ui_badge("pass", "success"),
            ui_badge(r$status, "secondary")
          ),
          tags$code(class = "text-body-secondary ms-1", r$check_id)
        ),
        tags$p(class = "fw-medium", r$message)
      )
    })

    affected <- reactive(result_subject_ids(selected_result()))

    output$detail_body <- renderUI({
      req(results_r(), selected())
      r <- selected_result()
      tables <- list(
        records = list("Affected records", r$flagged_records),
        summary = list("Summary", r$summary_table),
        subjects = list("Subjects", r$subject_list)
      )
      tables <- Filter(function(t) !is.null(t[[2]]) && nrow(t[[2]]) > 0, tables)
      tagList(
        div(class = "detail-label", "What is checked"),
        tags$p(r$rule),
        div(class = "detail-label", "What to do"),
        tags$p(r$guidance),
        if (finding_has_profile(r)) {
          tagList(
            div(
              class = "toolbar mt-3 mb-2",
              selectInput(
                ns("subject"),
                sprintf("Affected subject (%d)", length(affected())),
                choices = affected(), selectize = FALSE, width = "220px"
              ),
              div(
                class = "btn-group",
                actionButton(
                  ns("prev_subject"), "Previous", icon = icon("chevron-left"),
                  class = "btn-outline-secondary"
                ),
                actionButton(
                  ns("next_subject"), "Next", icon = icon("chevron-right"),
                  class = "btn-outline-secondary"
                )
              ),
              actionLink(
                ns("to_profiles"), "Open in Profiles",
                icon = icon("arrow-up-right-from-square"),
                class = "ms-auto pb-2"
              )
            ),
            plotOutput(ns("plot"), height = "340px")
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

    output$plot <- renderPlot({
      r <- selected_result()
      req(input$subject %in% affected())
      d <- add_review_columns(data_r())
      sub <- d[as.character(d$ID) == input$subject, , drop = FALSE]
      sub$flagged <- sub$.rowid %in% r$flagged_records[[".rowid"]]
      p <- plot_subject_profile(sub, input$subject)
      validate(need(!is.null(p), "This subject has no observations to plot."))
      p
    }, res = 96)

    detail_table <- function(get) {
      DT::renderDT({
        data <- get(selected_result())
        req(!is.null(data), nrow(data) > 0)
        DT::datatable(
          signif_doubles(data),
          class = "compact nowrap",
          options = list(pageLength = 10, scrollX = TRUE, dom = "tp"),
          rownames = FALSE
        )
      })
    }
    output$tbl_records <- detail_table(function(r) {
      if (!is.null(r$flagged_records)) order_record_columns(r$flagged_records)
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
        readr::write_csv(
          export_flagged_records(attr(results_r(), "results"), raw_r()), file,
          na = ""
        )
      }
    )
    output$dl_tables <- downloadHandler(
      filename = function() "pmxdchk_subject_and_summary_tables.csv",
      content = function(file) {
        readr::write_csv(
          export_finding_tables(attr(results_r(), "results")), file,
          na = ""
        )
      }
    )
    output$dl_run <- downloadHandler(
      filename = function() "pmxdchk_run_information.csv",
      content = function(file) {
        readr::write_csv(export_run_info(req(run_r()), findings()), file)
      }
    )

    list(
      to_profiles = reactive(to_profiles()),
      triage = reactive(
        export()[, c("check_id", "triage_state", "triage_comment")]
      )
    )
  })
}
