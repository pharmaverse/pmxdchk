#' Session-local requests; drop late replies after a context change.
#' @noRd
review_job <- function(session) {
  state <- shiny::reactiveVal(list(stage = "idle"))
  job <- new.env(parent = emptyenv())
  job$generation <- 0L
  invalidate <- function() {
    job$generation <- job$generation + 1L
  }
  clear <- function() {
    invalidate()
    state(list(stage = "idle"))
  }
  session$onSessionEnded(invalidate)
  run <- function(operation) {
    if (identical(shiny::isolate(state())$stage, "pending")) {
      return(invisible(NULL))
    }
    clear()
    token <- job$generation
    state(list(stage = "pending"))
    finish <- function(value) {
      if (job$generation == token) state(list(stage = "done", value = value))
      invisible(NULL)
    }
    fail <- function(err) {
      if (job$generation == token) state(list(stage = "error"))
      invisible(NULL)
    }
    tryCatch(
      {
        result <- operation()
        if (promises::is.promise(result)) {
          promises::then(result, finish, fail)
        } else {
          finish(result)
        }
      },
      error = fail
    )
    invisible(NULL)
  }
  list(state = state, run = run, clear = clear)
}

#' @noRd
job_message <- function(stage) {
  switch(stage,
    pending = shiny::div(
      class = "small mt-2", role = "status", shiny::icon("hourglass-half"),
      " Waiting for the provider..."
    ),
    error = shiny::div(
      class = "text-danger mt-2", role = "alert",
      "No valid response. Check model access, format and timeout. ",
      "Rule results are unchanged."
    )
  )
}

#' @noRd
destination <- function(p) {
  shiny::div(
    class = "small text-body-secondary text-break mb-2",
    shiny::tags$strong(p$model), " at ", p$url
  )
}

#' @noRd
request_preview <- function(body, id, label) {
  shiny::tagList(
    shiny::tags$details(
      class = "small mb-2",
      shiny::tags$summary("Exact request body"),
      shiny::tags$pre(
        style = "white-space:pre-wrap;overflow-wrap:anywhere;max-height:16rem;",
        json_text(body, pretty = TRUE)
      )
    ),
    preview_button(id, fingerprint(body), "paper-plane", label)
  )
}

#' @noRd
preview_button <- function(id, token, icon, label) {
  shiny::tags$button(
    type = "button", class = "btn btn-sm btn-outline-primary",
    `data-input` = id, `data-token` = token,
    onclick = paste0(
      "Shiny.setInputValue(this.dataset.input, this.dataset.token,",
      "{priority:'event'});"
    ),
    shiny::icon(icon), label
  )
}

#' @noRd
review_text <- function(value, labels) {
  shiny::tagList(lapply(names(labels), function(field) {
    shiny::tagList(
      shiny::div(class = "detail-label", labels[[field]]),
      shiny::tags$p(value[[field]])
    )
  }))
}

#' @noRd
mod_model_ui <- function(id, provider) {
  ns <- shiny::NS(id)
  scopes <- c(
    "L1: Summary" = "summary", "L2: Flagged rows" = "flagged",
    "L3: One ID window" = "subject"
  )
  scopes <- scopes[seq_len(match(provider$max_scope, scopes))]
  shiny::conditionalPanel(
    "output.available === true",
    ns = ns,
    shiny::div(
      class = "assistant-review mb-3",
      shiny::tags$strong(shiny::icon("lightbulb"), " AI Review"),
      destination(provider),
      if (length(scopes) > 1L) {
        shiny::radioButtons(
          ns("scope"), "Evidence", scopes,
          inline = TRUE, selected = "summary"
        )
      } else {
        shiny::div(class = "small mb-2", "L1: Summary only")
      },
      shiny::uiOutput(ns("subject_ui")),
      shiny::conditionalPanel(
        "!output.open",
        ns = ns, shiny::uiOutput(ns("evidence"))
      ),
      shiny::div(`aria-live` = "polite", shiny::uiOutput(ns("draft"))),
      shiny::conditionalPanel(
        "output.open",
        ns = ns,
        shiny::actionButton(
          ns("append"), "Append query to comment",
          icon = shiny::icon("plus"),
          class = "btn-sm btn-outline-primary"
        ),
        shiny::actionButton(
          ns("dismiss"), "Dismiss",
          icon = shiny::icon("xmark"),
          class = "btn-sm btn-outline-secondary"
        )
      )
    )
  )
}

#' @noRd
mod_model_server <- function(id, provider, results_r, selected, enabled,
                             append_query) {
  shiny::moduleServer(id, function(input, output, session) {
    job <- review_job(session)
    available <- shiny::reactive({
      isTRUE(enabled()) && !is.null(selected()) &&
        identical(attr(results_r(), "results")[[selected()]]$status, "flag")
    })
    scope <- shiny::reactiveVal("summary")
    shiny::observeEvent(input$scope,
      {
        if (available()) scope(input$scope)
      },
      priority = 6
    )
    shiny::observeEvent(list(results_r(), selected(), enabled()),
      {
        scope("summary")
        if (provider$max_scope != "summary") {
          shiny::updateRadioButtons(session, "scope", selected = "summary")
        }
      },
      priority = 5
    )
    output$subject_ui <- shiny::renderUI({
      if (!available() || !identical(scope(), "subject")) {
        return(NULL)
      }
      ids <- attr(results_r(), "results")[[selected()]]$subjects
      shiny::selectInput(
        session$ns("subject"), "Affected ID (local only)",
        choices = c("Choose an ID" = "", ids), selected = "", selectize = FALSE
      )
    })
    subject <- shiny::reactive({
      if (identical(scope(), "subject")) input$subject
    })
    evidence <- shiny::reactive({
      if (!available()) {
        return(NULL)
      }
      tryCatch(
        {
          check_scope(scope(), provider$max_scope)
          build_ai_evidence(results_r(), selected(), scope(), subject())
        },
        error = function(err) NULL
      )
    })
    shiny::observeEvent(list(results_r(), selected(), scope(), subject()),
      {
        job$clear()
      },
      priority = 4
    )
    shiny::observeEvent(enabled(),
      {
        if (!isTRUE(enabled())) job$clear()
      },
      ignoreNULL = FALSE,
      priority = 4
    )
    output$available <- function(...) available()
    output$open <- function(...) identical(job$state()$stage, "done")
    for (name in c("available", "open")) {
      shiny::outputOptions(output, name, suspendWhenHidden = FALSE)
    }

    output$evidence <- shiny::renderUI({
      if (!available()) {
        return(NULL)
      }
      e <- evidence()
      if (is.null(e)) {
        return(shiny::div(
          class = "text-body-secondary small",
          "No eligible records or unique ID selected. Summary is available."
        ))
      }
      shiny::tagList(
        shiny::tags$p(
          class = "small mb-1", e$check_id, ": ", e$n_flagged, " ", e$unit,
          if (e$n_flagged != 1) "s", " flagged. ",
          if (scope() == "summary") {
            "Rule summary only. No record values."
          } else {
            paste(nrow(e$records), "rows. Patterns may identify people.")
          }
        ),
        if (!is.null(e$observed_rule_branch)) {
          shiny::p(
            class = "small mb-1", "Observed by R: ",
            gsub("_", " ", e$observed_rule_branch)
          )
        },
        if (nrow(e$related)) {
          shiny::tags$details(
            class = "small mb-2", open = NA,
            shiny::tags$summary("Related flags"),
            shiny::tags$ul(lapply(seq_len(nrow(e$related)), function(i) {
              link <- e$related[i, ]
              shiny::tags$li(
                link$check_id, ": shared rows ", link$shared_rows,
                ", shared IDs ", link$shared_ids
              )
            }))
          )
        },
        if (job$state()$stage != "pending") {
          request_preview(
            review_request(provider, e, FALSE)$body, session$ns("send"),
            "Confirm and send"
          )
        }
      )
    })

    shiny::observeEvent(input$send,
      {
        shiny::req(available(), !is.null(evidence()))
        snapshot <- evidence()
        shiny::req(identical(input$send, fingerprint(
          review_request(provider, snapshot, FALSE)$body
        )))
        job$run(function() model_review(provider, snapshot, async = TRUE))
      },
      priority = -1
    )
    shiny::observeEvent(input$dismiss, job$clear())
    shiny::observeEvent(input$local_query,
      {
        shiny::req(
          available(), job$state()$stage == "error", evidence(),
          identical(input$local_query, fingerprint(evidence()))
        )
        query <- mock_review(evidence())$draft_query
        append_query(selected(), paste("[Local template]", query))
        job$clear()
      },
      priority = -2
    )
    shiny::observeEvent(input$append,
      {
        value <- job$state()$value
        shiny::req(
          available(), !is.null(value), selected() %in% value$evidence_ids
        )
        append_query(
          selected(), paste("[AI draft]", selected(), value$draft_query)
        )
        job$clear()
      },
      priority = -2
    )
    output$draft <- shiny::renderUI({
      if (!available()) {
        return(NULL)
      }
      state <- job$state()
      if (state$stage == "error" && !is.null(evidence())) {
        return(shiny::tagList(
          job_message("error"),
          shiny::div(class = "detail-label", "Local template"),
          shiny::p(mock_review(evidence())$draft_query),
          preview_button(
            session$ns("local_query"), fingerprint(evidence()),
            "plus", "Append template to comment"
          )
        ))
      }
      if (state$stage != "done") {
        return(job_message(state$stage))
      }
      shiny::tagList(
        shiny::div(class = "small text-body-secondary", "Unverified draft"),
        review_text(state$value, c(
          explanation = "Interpretation", hypothesis = "Possible cause",
          modeling_impact = "Potential modeling impact",
          next_step = "Suggested verification", draft_query = "Draft query"
        )),
        shiny::tags$p(
          class = "small", "Cited checks: ",
          paste(state$value$evidence_ids, collapse = ", ")
        )
      )
    })
  })
}
