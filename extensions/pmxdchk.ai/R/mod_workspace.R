#' The local extension is never loaded by the browser-only demo.
#' @noRd
mod_workspace_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("notice")),
    shiny::conditionalPanel(
      "output.ready === true",
      ns = ns,
      shiny::uiOutput(ns("summary")),
      shiny::uiOutput(ns("commentary")),
      shiny::uiOutput(ns("study"))
    )
  )
}

#' @noRd
mod_workspace_server <- function(id, provider, results_r, enabled) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    live <- inherits(provider, "pmxdchk_model")
    job <- review_job(session)
    output$ready <- function(...) isTRUE(enabled())
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)
    output$notice <- shiny::renderUI({
      if (!isTRUE(enabled())) {
        shiny::div(
          class = "alert alert-secondary", shiny::icon("lock"),
          "Review off or no current run. Check Data, mapping and thresholds."
        )
      }
    })
    summary <- shiny::reactive({
      if (isTRUE(enabled())) review_summary(results_r())
    })
    shiny::observeEvent(results_r(), job$clear(), ignoreNULL = FALSE)
    shiny::observeEvent(enabled(),
      {
        if (!isTRUE(enabled())) job$clear()
      },
      ignoreNULL = FALSE
    )
    output$summary <- shiny::renderUI({
      s <- shiny::req(summary())
      design <- setdiff(attr(results_r(), "study_type"), "All")
      bslib::card(
        bslib::card_header(
          "Run review",
          shiny::span(
            class = "ms-auto small text-body-secondary",
            "Inferred design:",
            if (length(design)) paste(design, collapse = ", ") else "Unknown"
          )
        ),
        shiny::div(
          class = "d-flex flex-wrap gap-3",
          lapply(names(s$counts), function(status) {
            shiny::span(shiny::tags$strong(s$counts[[status]]), " ", status)
          })
        ),
        if (length(s$flagged)) {
          shiny::tags$details(
            shiny::tags$summary("Flags by severity"),
            study_table(s$context)
          )
        },
        if (live && length(s$flagged)) {
          shiny::div(
            destination(provider),
            request_preview(
              review_request(provider, s, TRUE)$body, ns("summarize"),
              "Send summary for review"
            )
          )
        }
      )
    })
    shiny::observeEvent(input$summarize, {
      shiny::req(live, isTRUE(enabled()), length(summary()$flagged) > 0L)
      snapshot <- summary()
      shiny::req(identical(input$summarize, fingerprint(
        review_request(provider, snapshot, TRUE)$body
      )))
      job$run(function() model_review(provider, snapshot, TRUE, TRUE))
    })
    output$commentary <- shiny::renderUI({
      if (!isTRUE(enabled())) {
        return(NULL)
      }
      state <- job$state()
      if (state$stage != "done") {
        return(job_message(state$stage))
      }
      shiny::div(
        class = "assistant-review my-3",
        shiny::h5("Run assessment (unverified)"),
        review_text(state$value, c(
          overview = "Overview", priorities = "Suggested priorities",
          limitations = "Limitations"
        )),
        shiny::p(
          "Cited checks: ", paste(state$value$evidence_ids, collapse = ", ")
        )
      )
    })
    output$study <- shiny::renderUI({
      shiny::tagList(
        if (live && !provider$documents) {
          shiny::div(
            class = "small text-body-secondary mb-2", shiny::icon("lock"),
            "Model document requests disabled. Local R review only."
          )
        },
        mod_study_ui(ns("rules"), provider)
      )
    })
    mod_study_server("rules", provider, results_r, enabled)
  })
}
