#' Optional review controls within a finding
#' @noRd
mod_assistant_ui <- function(id, assistant) {
  ns <- NS(id)
  preview <- identical(assistant$mode, "preview")
  conditionalPanel(
    "output.available === true", ns = ns,
    div(
      class = "assistant-review mb-3",
      div(
        class = "d-flex flex-wrap gap-2 align-items-center",
        tags$strong(icon("lightbulb"), " AI Review"),
        ui_badge(
          if (preview) "Pre-generated example" else "Offline mock", "info"
        ),
        conditionalPanel(
          "!output.open", ns = ns, class = "ms-auto",
          actionButton(
            ns("review"), if (preview) "Show example" else "Review finding",
            icon = icon("comment-dots"), class = "btn-sm btn-outline-primary"
          )
        )
      ),
      tags$div(
        class = "text-body-secondary small mt-1",
        if (preview) "Fixed example for the built-in dataset. " else
          "Summary only. No records or identifiers. ",
        "No model or network request."
      ),
      uiOutput(ns("evidence")),
      div(`aria-live` = "polite", uiOutput(ns("draft"))),
      conditionalPanel(
        "output.open", ns = ns,
        div(
          class = "d-flex flex-wrap gap-2 mt-2",
          actionButton(
            ns("append"), "Append query to comment", icon = icon("plus"),
            class = "btn-sm btn-outline-primary"
          ),
          actionButton(
            ns("dismiss"), "Dismiss", icon = icon("xmark"),
            class = "btn-sm btn-outline-secondary"
          )
        )
      )
    )
  )
}

#' Show overlap counts computed by the checks, not the provider
#' @noRd
assistant_overlap <- function(related) {
  if (!nrow(related)) {
    return(tags$p("No shared flagged rows or IDs reported."))
  }
  registry <- check_registry()
  tagList(
    div(class = "detail-label", "Related flags"),
    tags$ul(
      class = "mb-1",
      lapply(seq_len(nrow(related)), function(i) {
        n <- related$shared_rows[i]
        m <- related$shared_ids[i]
        id <- related$check_id[i]
        tags$li(
          tags$code(id), " ", registry[[id]]$title, ": ",
          paste(c(
            if (n) flagged_label(n, "shared row"),
            if (m) flagged_label(m, "shared ID")
          ), collapse = ", ")
        )
      })
    ),
    tags$p(
      class = "small text-body-secondary",
      "Overlap does not establish a common cause."
    )
  )
}

#' Review one flag at a time without access to triage or subject decisions
#' @noRd
mod_assistant_server <- function(id, assistant, results_r, selected, enabled,
                                 append_query) {
  moduleServer(id, function(input, output, session) {
    draft <- reactiveVal(NULL)
    available <- reactive({
      isTRUE(enabled()) && !is.null(selected()) &&
        identical(attr(results_r(), "results")[[selected()]]$status, "flag")
    })
    evidence <- reactive({
      req(available())
      review_evidence(results_r(), selected())
    })

    observeEvent(list(results_r(), selected()), {
      draft(NULL)
    }, priority = 4)
    # Input bindings can change without changing review permissions.
    observeEvent(enabled(), {
      if (!isTRUE(enabled())) draft(NULL)
    }, ignoreNULL = FALSE, priority = 4)
    output$available <- function(...) available()
    output$open <- function(...) !is.null(draft())
    outputOptions(output, "available", suspendWhenHidden = FALSE)
    outputOptions(output, "open", suspendWhenHidden = FALSE)

    output$evidence <- renderUI({
      if (!available()) {
        return(NULL)
      }
      e <- evidence()
      tags$details(
        class = "small mt-2",
        tags$summary("Evidence summary"),
        tags$p(
          class = "mt-2 mb-1", tags$code(e$check_id), " ", e$title, " (",
          e$severity, "): ", flagged_label(e$n_flagged, e$unit), " flagged."
        ),
        tags$p(class = "mb-1", e$rule),
        tags$p(class = "mb-1", e$guidance),
        if (is.null(draft())) assistant_overlap(e$related)
      )
    })

    observeEvent(input$review, {
      req(available())
      value <- tryCatch(
        assistant_draft(assistant, evidence()),
        error = function(err) NULL
      )
      if (is.null(value)) {
        showNotification(
          "Review unavailable. The rule results are unchanged.",
          type = "warning"
        )
      }
      draft(if (!is.null(value)) list(id = selected(), answer = value))
    })
    observeEvent(input$dismiss, draft(NULL))
    observeEvent(input$append, {
      req(available(), draft(), identical(draft()$id, selected()))
      prefix <- if (assistant$mode == "preview") {
        "[AI example]"
      } else {
        "[AI mock]"
      }
      append_query(draft()$id, paste(prefix, draft()$answer$draft_query))
      draft(NULL)
    }, priority = -1)

    output$draft <- renderUI({
      if (!available() || is.null(draft())) {
        return(NULL)
      }
      answer <- draft()$answer
      tagList(
        div(class = "detail-label mt-3", "Interpretation"),
        tags$p(answer$explanation),
        assistant_overlap(evidence()$related),
        div(class = "detail-label", "Suggested verification"),
        tags$p(answer$next_step),
        div(class = "detail-label", "Draft query"),
        tags$p(class = "mb-1", answer$draft_query)
      )
    })
  })
}
