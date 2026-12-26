#' @noRd
mod_study_ui <- function(id, provider) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::layout_columns(
      col_widths = bslib::breakpoints(lg = c(5, 7)), fill = FALSE,
      bslib::card(
        bslib::card_header("1. Study input"),
        shiny::selectInput(
          ns("task"), "Review method",
          width = "100%", selectize = FALSE,
          choices = c(
            "Auto: PK timing or data spec" = "auto",
            "Protocol: PK timing facts" = "facts",
            "Data spec: local R only" = "spec",
            "Other narrative or QC lines" = "general"
          )
        ),
        shiny::radioButtons(
          ns("input_type"), "Source",
          c("Example" = "example", "Paste" = "paste", "File" = "file"),
          inline = TRUE
        ),
        shiny::conditionalPanel(
          "input.input_type === 'file'",
          ns = ns,
          shiny::fileInput(
            ns("file"), "Study document",
            width = "100%",
            accept = c(".txt", ".md", ".csv", ".tsv", ".pdf", ".docx", ".xlsx")
          ),
          shiny::conditionalPanel(
            "output.is_workbook === true",
            ns = ns,
            shiny::textInput(ns("sheet"), "Variables worksheet (XLSX)",
              placeholder = "Variables", width = "100%"
            )
          )
        ),
        shiny::conditionalPanel(
          "input.input_type === 'paste'",
          ns = ns,
          shiny::textAreaInput(
            ns("text"), "Study text",
            rows = 5, width = "100%"
          )
        ),
        shiny::div(
          shiny::actionButton(
            ns("load"), "Load locally",
            icon = shiny::icon("file-lines"),
            class = "btn-sm btn-outline-primary"
          )
        ),
        shiny::uiOutput(ns("bounds")),
        shiny::uiOutput(ns("excerpt")),
        shiny::uiOutput(ns("progress"))
      ),
      bslib::card(
        bslib::card_header("2. Verify draft rules"),
        shiny::conditionalPanel(
          "output.timing_ready === true",
          ns = ns,
          bslib::layout_columns(
            col_widths = bslib::breakpoints(sm = c(6, 6)), fill = FALSE,
            shiny::textInput(ns("timing_filter"), "Local filter",
              width = "100%",
              placeholder = "ARM=A;PERIOD=1"
            ),
            shiny::textInput(ns("timing_group"), "Sample groups",
              width = "100%",
              placeholder = "ID;OCC"
            )
          )
        ),
        shiny::uiOutput(ns("proposals")),
        shiny::conditionalPanel(
          "output.ready === true",
          ns = ns, manual_rule_ui(ns)
        ),
        shiny::conditionalPanel(
          "output.has_rules === true",
          ns = ns,
          shiny::conditionalPanel(
            "output.needs_units === true",
            ns = ns,
            shiny::div(
              class = "small text-body-secondary",
              shiny::textOutput(ns("unit_hint"))
            ),
            shiny::textInput(
              ns("units"), "Verified analysis units",
              width = "100%",
              placeholder = "AMT=mg;TIME=h;DUR=h"
            )
          ),
          shiny::conditionalPanel(
            "output.needs_scope === true",
            ns = ns,
            shiny::checkboxInput(
              ns("scope_ok"),
              width = "100%",
              "I verified the population, occasion, time origin and tolerances."
            )
          ),
          shiny::uiOutput(ns("source_ui")),
          shiny::textInput(ns("reviewer"), "Reviewer", width = "100%"),
          shiny::textOutput(ns("selection_count"), inline = TRUE),
          shiny::uiOutput(ns("approval"))
        )
      )
    ),
    shiny::div(
      role = "alert", class = "text-danger my-2", shiny::textOutput(ns("error"))
    ),
    shiny::uiOutput(ns("report"))
  )
}

#' @noRd
study_preview <- function(x, route, dataset) {
  labels <- c(
    facts = "PK timing facts", general = "General rules",
    spec = "Data spec / local R only"
  )
  preview <- ifelse(
    x$location == paste("Line", x$line),
    sprintf("%d: %s", x$line, x$text),
    sprintf("%d [%s] %s", x$line, x$location, x$text)
  )
  shiny::div(
    class = "mb-2",
    shiny::strong(labels[[route]], if (length(dataset)) paste("/", dataset)),
    shiny::tags$pre(
      class = "mt-2 small",
      style = "max-height:18rem;white-space:pre-wrap;overflow-wrap:anywhere",
      paste(preview, collapse = "\n")
    )
  )
}

#' @noRd
review_summary_ui <- function(ns, facts, review, proposals) {
  count <- length(unique(review$line))
  candidates <- if (NROW(proposals) == 1L) "candidate" else "candidates"
  pending <- if (count == 1L) "line for review" else "lines for review"
  shiny::tagList(
    shiny::div(
      class = "d-flex flex-wrap gap-3 mb-2",
      shiny::strong(paste(NROW(proposals), candidates)),
      if (count) shiny::span(paste(count, pending))
    ),
    if (NROW(facts)) {
      shiny::tags$details(
        class = "small mb-2",
        shiny::tags$summary("Timing evidence"),
        study_table(facts[intersect(
          c(
            "line", "event", "reference", "time", "unit", "plus_minus",
            "offset_unit",
            "model_time", "model_unit", "model_offset", "reason"
          ), names(facts)
        )])
      )
    },
    if (NROW(review)) {
      shiny::tags$details(
        class = "small mb-2",
        open = if (!NROW(proposals)) NA,
        shiny::tags$summary("Unresolved lines and reasons"),
        study_table(review)
      )
    },
    if (NROW(proposals) > 8L) {
      # Filtering only changes visibility; the selection stays in one input.
      shiny::tags$input(
        type = "search", class = "form-control form-control-sm mb-2",
        placeholder = "Filter by field, template or citation",
        "aria-label" = "Filter candidates", "data-target" = ns("selected"),
        oninput = paste0(
          "const term=this.value.toLowerCase();",
          "document.getElementById(this.dataset.target)",
          ".querySelectorAll('.checkbox')",
          ".forEach(el=>{el.hidden=",
          "!el.textContent.toLowerCase().includes(term);});"
        )
      )
    }
  )
}

#' @noRd
manual_rule_ui <- function(ns) {
  kinds <- study_rule_catalogue()$kind
  shiny::tags$details(
    class = "mb-3", shiny::tags$summary("Add a manual rule"),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = c(4, 8)), fill = FALSE,
      shiny::numericInput(ns("line"), "Line", 1, min = 1, step = 1),
      shiny::selectInput(ns("kind"), "Template", kinds, selected = "dose")
    ),
    shiny::textInput(ns("quote"), "Quote (default: line)", width = "100%"),
    shiny::div(
      class = "small text-body-secondary", shiny::textOutput(ns("meaning"))
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = c(6, 6)), fill = FALSE,
      shiny::textInput(ns("field"), "Field", placeholder = "AMT"),
      shiny::textInput(ns("values"), "Values", placeholder = "50;100"),
      shiny::textInput(ns("unit"), "Unit", placeholder = "mg"),
      shiny::numericInput(ns("tolerance"), "Tolerance", 0, min = 0),
      shiny::textInput(ns("where"), "Filter", placeholder = "ARM=A;PERIOD=1"),
      shiny::textInput(ns("group"), "Group or keys", placeholder = "ID;PERIOD")
    ),
    shiny::actionButton(
      ns("add"), "Add for review",
      class = "btn-sm btn-outline-primary",
      icon = shiny::icon("plus")
    )
  )
}

#' @noRd
proposal_label <- function(r) {
  if (r$origin == "Local spec") {
    return(shiny::span(
      class = "text-break",
      shiny::strong(if (r$kind == "key") r$group else r$field),
      " / ", r$kind, " ", r$values,
      shiny::span(class = "small text-body-secondary", " / ", r$location),
      shiny::span(class = "d-block small text-body-secondary mb-1", r$quote)
    ))
  }
  fields <- c(
    field = "Field", values = "Values", unit = "Unit",
    where = "Filter", group = "Group", tolerance = "Tolerance"
  )
  parts <- vapply(names(fields), function(key) {
    if (nzchar(r[[key]])) paste0(fields[[key]], ": ", r[[key]]) else ""
  }, character(1))
  location <- r$location
  if (location != paste("Line", r$line)) {
    location <- paste0(location, " (line ", r$line, ")")
  }
  shiny::span(
    class = "text-break",
    shiny::tags$strong(r$check_id, " / ", gsub("_", " ", r$kind)),
    if (r$kind == "sample_window") {
      w <- tokens(r$values)
      shiny::span(
        class = "d-block",
        paste("NTIME", w[1], r$unit, " / early", w[2], " / late", w[3])
      )
    },
    shiny::span(
      class = "d-block ms-4 small",
      paste(parts[nzchar(parts)], collapse = " | ")
    ),
    shiny::span(
      class = "d-block ms-4 mb-2 small text-body-secondary",
      paste0(r$origin, " / ", location, ": "), shiny::tags$q(r$quote)
    )
  )
}

#' @noRd
study_table <- function(data) {
  labels <- c(
    severity = "Severity", title = "Finding",
    rule_id = "Rule", check_id = "Check", kind = "Template", field = "Field",
    line = "Line", location = "Source", event = "Event", time = "Time",
    unit = "Unit", plus_minus = "+/-", offset_unit = "Offset unit",
    model_time = "AI time", model_unit = "AI unit", model_offset = "AI +/-",
    reference = "Time reference",
    status = "Outcome", n_assessed = "Assessed", n_flagged = "Flagged",
    n_review = "Review", count_unit = "Unit", reason = "Reason",
    dataset_row = "Analysis row", source_row = "Source row"
  )
  cell <- function(name, x) {
    if (is.na(x)) {
      return(shiny::tags$td())
    }
    if (name == "status") {
      colors <- c(
        pass = "success", flag = "danger",
        skip = "secondary", review = "warning"
      )
      return(shiny::tags$td(shiny::span(
        class = paste0("badge text-bg-", colors[[x]]), x
      )))
    }
    if (name == "kind") x <- gsub("_", " ", x)
    shiny::tags$td(
      class = if (name != "reason") "text-nowrap", as.character(x)
    )
  }
  shiny::div(
    class = "table-responsive", style = "max-height:25rem;",
    shiny::tags$table(
      class = "table table-sm align-middle small",
      shiny::tags$thead(shiny::tags$tr(lapply(
        unname(labels[names(data)]), shiny::tags$th
      ))),
      shiny::tags$tbody(lapply(seq_len(nrow(data)), function(i) {
        shiny::tags$tr(lapply(names(data), function(name) {
          cell(name, data[[name]][i])
        }))
      }))
    )
  )
}

#' @noRd
study_report_ui <- function(ns, results) {
  details <- attr(results, "details")
  totals <- results[c(
    "rule_id", "status", "field", "kind", "n_flagged", "n_review", "n_assessed",
    "count_unit", "check_id", "reason"
  )]
  bslib::card(
    bslib::card_header(
      class = "d-flex flex-wrap gap-1 justify-content-between",
      shiny::span("3. Study results"),
      shiny::span(
        class = "small text-break",
        results$reviewer[1], " / ", results$approved_utc[1]
      )
    ),
    study_table(totals),
    shiny::div(
      class = "d-flex flex-wrap gap-2",
      shiny::downloadButton(ns("audit"), "Rules and results", class = "btn-sm"),
      if (nrow(details)) {
        shiny::downloadButton(
          ns("exceptions"), "All exceptions",
          class = "btn-sm"
        )
      }
    ),
    if (nrow(details)) {
      shiny::tags$details(
        shiny::tags$summary(
          paste("Exceptions:", min(nrow(details), 50), "of", nrow(details))
        ),
        study_table(utils::head(details, 50))
      )
    }
  )
}
