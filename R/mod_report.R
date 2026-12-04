#' Report module UI
#'
#' Options of the check report and the button that downloads it.
#'
#' @param id Module id.
#' @return A UI definition.
#' @noRd
mod_report_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("notice")),
    conditionalPanel(
      "output.has_results", ns = ns,
      bslib::card(
        style = "max-width: 760px;",
        bslib::card_header("Check report"),
        tags$p(
          class = "text-body-secondary",
          "One HTML file with the key figures, the findings with your ",
          "decisions and comments, and for each finding its rule, what to do, ",
          "and the affected records and subjects, with their ",
          "concentration-time profiles. Open it in a browser; print it from ",
          "there to get a PDF."
        ),
        textInput(
          ns("title"), "Report title", "Dataset check report", width = "100%"
        ),
        radioButtons(
          ns("detail"), "Describe in detail",
          choices = c(
            "The findings to review" = "review", "Every check that ran" = "all"
          )
        ),
        numericInput(
          ns("max_rows"), "Rows shown per table", 50, min = 1, step = 10,
          width = "220px"
        ),
        checkboxInput(ns("plots"), "Include the plots", TRUE),
        div(
          downloadButton(
            ns("download"), "Download report (HTML)", class = "btn-primary"
          )
        )
      )
    )
  )
}

#' Report module server
#'
#' @param id Module id.
#' @param results_r A reactive returning the findings tibble from
#'   [run_nmpk_checks()] (with check results attached), or `NULL`.
#' @param triage_r A reactive returning the review decisions as a data frame
#'   with `check_id`, `triage_state`, and `triage_comment`.
#' @param run_r A reactive returning how the findings were produced, see
#'   `export_run_info()`.
#' @param data_r A reactive returning the mapped dataset, for the plots.
#' @return Invisibly `NULL`.
#' @noRd
mod_report_server <- function(id, results_r, triage_r, run_r,
                              data_r = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    output$notice <- renderUI({
      if (is.null(results_r())) {
        ui_notice("Run checks on the Data tab to write a report.")
      }
    })

    output$has_results <- reactive(!is.null(results_r()))
    outputOptions(output, "has_results", suspendWhenHidden = FALSE)

    output$download <- downloadHandler(
      filename = function() "pmxdchk_check_report.html",
      content = function(file) {
        max_rows <- input$max_rows
        if (!isTRUE(max_rows >= 1)) {
          max_rows <- 50
        }
        withProgress(message = "Writing the report...", value = 0.5, {
          report <- build_check_report(
            req(results_r()), run_r(),
            title = input$title, detail = input$detail,
            triage = triage_r(), max_rows = max_rows,
            data = if (isTRUE(input$plots)) data_r()
          )
          htmltools::save_html(report, file)
        })
      }
    )

    invisible(NULL)
  })
}
