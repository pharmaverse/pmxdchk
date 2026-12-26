#' @noRd
study_route <- function(input) {
  task <- input$task
  if (identical(input$input_type, "file") && !is.null(input$file) &&
        tolower(tools::file_ext(input$file$name)) %in%
          c("xlsx", "tsv", "csv")) {
    return("spec")
  }
  if (identical(input$input_type, "paste") && one_string(input$text, 5000000)) {
    header <- strsplit(input$text, "\n", fixed = TRUE)[[1]][1]
    if (grepl("[,\t]", header) &&
          grepl("\\bvariable([ _-]?name)?\\b", header, ignore.case = TRUE)) {
      return("spec")
    }
  }
  if (one_string(task) && task %in% c("facts", "spec", "general")) {
    return(task)
  }
  markup <- identical(input$input_type, "paste") && is.character(input$text) &&
    startsWith(trimws(input$text), "QC | ")
  if (identical(input$input_type, "example") || markup) {
    "general"
  } else {
    "facts"
  }
}

#' @noRd
local_spec_input <- function(input) {
  switch(input$input_type,
    example = spec_tables(data.frame(
      Dataset = "ADPPK", Variable = c("ID", "TIME", "DV"), Type = "num"
    )),
    paste = {
      format <- if (grepl("\t", input$text, fixed = TRUE)) "tsv" else "csv"
      spec_tables(read_spec_text(I(input$text), format))
    },
    file = {
      file <- input$file
      if (is.null(file) || nrow(file) != 1L) stop("Choose a specification.")
      sheet <- if (one_string(input$sheet)) input$sheet
      spec_tables(file$datapath, sheet = sheet,
                  format = tools::file_ext(file$name))
    },
    stop("Choose an input type.")
  )
}

#' @noRd
local_study_input <- function(input, route) {
  if (identical(input$input_type, "example") && route == "facts") {
    return(document_lines(c(
      "Post-dose PK sample collection", "PK draw at 1 h (+/- 0.25 h)",
      "PK draw at 2 h (+/- 0.5 h)"
    )))
  }
  switch(input$input_type,
    example = read_study_document(
      system.file("examples", "study.txt", package = "pmxdchk.ai")
    ),
    paste = document_lines(input$text),
    file = {
      file <- input$file
      if (is.null(file) || nrow(file) != 1L) stop("Choose a document.")
      sheet <- if (one_string(input$sheet)) input$sheet else 1L
      read_study_document(file$datapath, sheet, tools::file_ext(file$name))
    },
    stop("Choose an input type.")
  )
}

#' @noRd
local_source <- function(file) {
  if (is.null(file)) {
    return(NULL)
  }
  format <- tolower(tools::file_ext(file$name))
  if (nrow(file) != 1L || file$size > 20 * 1024^2 ||
        !format %in% c("csv", "xpt")) {
    stop("Expected a source CSV or XPT up to 20 MB.")
  }
  if (format == "xpt") {
    need_reader("haven")
    return(haven::read_xpt(file$datapath, .name_repair = "check_unique"))
  }
  source <- suppressWarnings(readr::read_csv(
    file$datapath,
    col_types = readr::cols(.default = readr::col_character()),
    name_repair = "check_unique", progress = FALSE, show_col_types = FALSE
  ))
  if (nrow(readr::problems(source))) stop("Invalid CSV.")
  source
}

#' Prefix spreadsheet formula starters in user and document text.
#' @noRd
write_study_csv <- function(tab, path) {
  for (field in names(tab)) {
    x <- tab[[field]]
    if (is.character(x)) {
      mask <- !is.na(x) & grepl("^[[:space:]]*[=+@-]", x)
      tab[[field]][mask] <- paste0("'", x[mask])
    }
  }
  readr::write_csv(tab, path, na = "")
}

#' @noRd
mod_study_server <- function(id, provider, results_r, enabled) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    live <- inherits(provider, "pmxdchk_model") && isTRUE(provider$documents)
    job <- review_job(session)
    route <- shiny::reactive(study_route(input))
    source_document <- shiny::reactiveVal(NULL)
    tables <- shiny::reactiveVal(NULL)
    available_sets <- shiny::reactive(unique(tables()$variables$Dataset))
    spec <- shiny::reactive({
      if (is.null(tables())) {
        return(NULL)
      }
      target <- NULL
      if (length(available_sets()) > 1L) {
        if (!one_string(input$dataset) ||
              !input$dataset %in% available_sets()) {
          return(NULL)
        }
        target <- input$dataset
      }
      tryCatch(spec_batch(tables(), target), error = function(e) {
        list(error = "Check the specification rows and size for this dataset.")
      })
    })
    document <- shiny::reactive({
      if (route() == "spec") spec()$document else source_document()
    })
    revision <- shiny::reactiveVal(0L)
    manual <- shiny::reactiveVal(NULL)
    report <- shiny::reactiveVal(NULL)
    problem_text <- shiny::reactiveVal("")
    load_error <- shiny::reactiveVal("")
    problem <- shiny::reactive({
      if (nzchar(load_error())) load_error() else problem_text()
    })
    output$error <- shiny::renderText(problem())
    clear <- function() {
      revision(shiny::isolate(revision()) + 1L)
      job$clear()
      shiny::updateTextInput(session, "timing_filter", value = "")
      shiny::updateTextInput(session, "timing_group", value = "")
      manual(NULL)
      report(NULL)
      problem_text("")
      shiny::updateCheckboxInput(session, "scope_ok", value = FALSE)
    }
    shiny::observeEvent(
      list(
        results_r(), enabled(), input$input_type, input$text,
        input$file, input$sheet, input$task
      ),
      {
        source_document(NULL)
        tables(NULL)
        load_error("")
        clear()
        shiny::updateTextInput(session, "units", value = "")
        shiny::updateTextInput(session, "reviewer", value = "")
      },
      priority = 10
    )
    shiny::observeEvent(input$load, {
      shiny::req(isTRUE(enabled()))
      clear()
      load_error("")
      source_document(NULL)
      tables(NULL)
      tryCatch(
        {
          if (route() == "spec") {
            tables(local_spec_input(input))
          } else {
            source_document(local_study_input(input, route()))
          }
        },
        error = function(e) {
          load_error(if (route() == "spec") {
            "Check the specification headers and worksheet. No model request."
          } else {
            "Check the document, worksheet and optional readers."
          })
        }
      )
    })
    output$bounds <- shiny::renderUI({
      if (route() == "spec") {
        sets <- available_sets()
        if (length(sets) > 1L) {
          return(shiny::selectInput(
            ns("dataset"), "Dataset", c("Choose a dataset" = "", sets),
            selected = "", width = "100%", selectize = FALSE
          ))
        }
        return(NULL)
      }
      d <- document()
      if (is.null(d)) {
        return(NULL)
      }
      shiny::tagList(
        if (nrow(d) > 30L) {
          shiny::tagList(
            shiny::textInput(ns("search"), "Find in document",
              width = "100%",
              placeholder = "PK sampling"
            ),
            shiny::uiOutput(ns("matches"))
          )
        },
        shiny::div(
          class = "small text-body-secondary",
          nrow(d), " lines available. Limit: 300 lines, 20,000 characters."
        ),
        bslib::layout_columns(
          col_widths = c(6, 6), fill = FALSE,
          shiny::numericInput(
            ns("first"), "First line", 1, 1, nrow(d),
            step = 1
          ),
          shiny::numericInput(ns("last"), "Last line", min(30, nrow(d)), 1,
            nrow(d),
            step = 1
          )
        )
      )
    })
    hits <- shiny::reactive({
      x <- source_document()
      if (is.null(x) || !one_string(input$search, 150)) {
        return(NULL)
      }
      which(grepl(tolower(trimws(input$search)), tolower(x$text), fixed = TRUE))
    })
    output$matches <- shiny::renderUI({
      if (is.null(hits())) {
        return(NULL)
      }
      if (!length(hits())) {
        return(shiny::span("No matching lines."))
      }
      i <- utils::head(hits(), 50L)
      x <- source_document()[i, ]
      labels <- paste(x$line, x$location, substr(x$text, 1L, 90L), sep = " / ")
      shiny::selectInput(
        ns("jump"), paste(length(i), "of", length(hits()), "matches"),
        c("Go to excerpt" = "", stats::setNames(i, labels)),
        selected = "",
        width = "100%", selectize = FALSE
      )
    })
    shiny::observeEvent(input$jump, {
      i <- suppressWarnings(as.integer(input$jump))
      shiny::req(isTRUE(enabled()), length(i) == 1L, i %in% hits())
      x <- source_document()
      shiny::updateNumericInput(session, "first", value = max(1L, i - 2L))
      shiny::updateNumericInput(session, "last", value = min(nrow(x), i + 2L))
    })
    selected <- shiny::reactive({
      d <- document()
      if (!isTRUE(enabled()) || is.null(d)) {
        return(NULL)
      }
      if (route() == "spec") {
        return(d)
      }
      limits <- c(input$first, input$last)
      if (length(limits) != 2 || !all(limits %in% d$line) ||
            limits[1] > limits[2]) {
        return(NULL)
      }
      lines <- d[seq.int(limits[1], limits[2]), , drop = FALSE]
      tryCatch(
        {
          excerpt(lines)
          document_lines(lines)
        },
        error = function(e) NULL
      )
    })
    shiny::observeEvent(selected(),
      {
        clear()
        if (!is.null(selected())) {
          shiny::updateNumericInput(session, "line", value = selected()$line[1])
        }
      },
      ignoreNULL = FALSE,
      priority = 5
    )
    output$ready <- function(...) !is.null(selected())
    request <- shiny::reactive({
      if (!live || is.null(selected()) || route() == "spec") {
        return(NULL)
      }
      if (route() == "facts") {
        fact_request(provider, selected())
      } else {
        extraction_request(provider, selected())
      }
    })
    output$excerpt <- shiny::renderUI({
      if (route() == "spec" && !is.null(spec()$error)) {
        return(shiny::p(class = "text-danger", spec()$error))
      }
      if (is.null(document())) {
        return(NULL)
      }
      x <- selected()
      if (is.null(x)) {
        return(shiny::p("Select a shorter, non-empty line range."))
      }
      shiny::tagList(
        study_preview(x, route(), spec()$dataset),
        if (route() == "facts" || (!live && route() == "general")) {
          shiny::actionButton(
            ns(if (live) "local_extract" else "extract"),
            if (route() == "facts") "Extract locally" else "Read QC lines",
            icon = shiny::icon("list-check"),
            class = "btn-sm btn-primary"
          )
        },
        if (!is.null(request()) && job$state()$stage != "pending") {
          shiny::tagList(
            destination(provider),
            shiny::p(
              class = "text-body-secondary small",
              "Study text may be confidential. Send only approved excerpts."
            ),
            request_preview(
              request(), ns("extract"),
              if (route() == "facts") "Send for PK facts" else "Send for rules"
            )
          )
        }
      )
    })
    extract <- function(local) {
      x <- shiny::req(selected())
      mode <- route()
      shiny::req(mode != "spec", job$state()$stage != "pending")
      if (!local) {
        shiny::req(
          live, !is.null(request()),
          identical(input$extract, fingerprint(request()))
        )
      }
      report(NULL)
      problem_text("")
      shiny::updateCheckboxInput(session, "scope_ok", value = FALSE)
      job$run(function() {
        if (mode == "facts") {
          if (local) {
            return(extract_study_facts(x))
          }
          return(facts_live(provider, x, async = TRUE))
        }
        if (local) {
          return(extract_study_rules(x, ai_mock()))
        }
        extract_live(provider, x, async = TRUE)
      })
    }
    shiny::observeEvent(input$extract, extract(!live), priority = -1)
    shiny::observeEvent(input$local_extract, extract(TRUE), priority = -1)
    output$progress <- shiny::renderUI(job_message(job$state()$stage))
    output$meaning <- shiny::renderText({
      cat <- study_rule_catalogue()
      cat$meaning[match(input$kind, cat$kind)]
    })
    shiny::observeEvent(input$add, {
      x <- shiny::req(selected())
      problem_text("")
      tryCatch(
        {
          p <- propose_study_rule(
            x, input$line, input$kind, input$values, input$field, input$unit,
            input$where, input$group, input$tolerance,
            if (nzchar(input$quote)) input$quote
          )
          if (NROW(manual()) >= 50L) stop("Too many rules in this excerpt.")
          manual(unique(rbind(manual(), p)))
        },
        error = function(e) problem_text(conditionMessage(e))
      )
    })
    output$timing_ready <- function(...) {
      route() == "facts" && NROW(job$state()$value$proposals) > 0L
    }
    batch <- shiny::reactive({
      if (route() == "spec") {
        return(spec())
      }
      value <- job$state()$value
      if (route() == "facts") {
        if (NROW(value$proposals)) {
          value$proposals <- tryCatch(
            scope_timing(
              value$proposals, selected(), input$timing_filter,
              input$timing_group
            ),
            error = function(e) NULL
          )
          if (is.null(value$proposals)) {
            value$error <- "Verify the local filter and grouping fields."
          }
        }
        return(value)
      }
      list(proposals = value)
    })
    drafts <- shiny::reactive({
      if (is.null(selected())) {
        return(NULL)
      }
      p <- batch()$proposals
      proposed <- unique(rbind(p, manual()))
      if (!NROW(proposed)) {
        return(NULL)
      }
      proposed
    })
    output$has_rules <- function(...) NROW(drafts()) > 0
    output$needs_scope <- function(...) needs_scope()
    output$needs_units <- function(...) any(nzchar(drafts()$unit))
    output$is_workbook <- function(...) {
      !is.null(input$file) &&
        identical(tolower(tools::file_ext(input$file$name)), "xlsx")
    }
    for (key in c(
      "ready", "has_rules", "needs_scope", "needs_units",
      "timing_ready", "is_workbook"
    )) {
      shiny::outputOptions(output, key, suspendWhenHidden = FALSE)
    }
    # Bind checkbox values to this particular set, not just to row positions.
    choices <- shiny::reactive({
      p <- drafts()
      if (NROW(p)) {
        paste(fingerprint(list(revision(), p)), seq_len(nrow(p)), sep = ":")
      }
    })
    needs_scope <- shiny::reactive({
      any(drafts()$kind %in% c("sample_window", "duration"))
    })
    verified_scope <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(list(choices(), input$selected, input$units),
      {
        verified_scope(FALSE)
        if (needs_scope()) {
          shiny::updateCheckboxInput(session, "scope_ok", value = FALSE)
        }
      },
      priority = 3
    )
    shiny::observeEvent(input$scope_ok,
      {
        verified_scope(isTRUE(input$scope_ok) && length(input$selected) > 0L &&
                         all(input$selected %in% choices()))
      },
      priority = 2
    )
    selected_rows <- shiny::reactive({
      index <- match(input$selected, choices())
      if (length(index) && !anyNA(index)) drafts()[index, , drop = FALSE]
    })
    can_approve <- shiny::reactive({
      rows <- selected_rows()
      isTRUE(enabled()) && NROW(rows) > 0L && one_string(input$reviewer, 80) &&
        (!any(rows$kind %in% c("sample_window", "duration")) ||
           verified_scope())
    })
    output$approval <- shiny::renderUI({
      button <- shiny::actionButton(
        ns("approve"), "Confirm selected and run",
        icon = shiny::icon("check"),
        class = "btn-primary", width = "100%"
      )
      if (!can_approve()) button$attribs$disabled <- "disabled"
      button
    })
    output$unit_hint <- shiny::renderText({
      rows <- selected_rows()
      i <- which(nzchar(rows$unit))
      if (!length(i)) {
        return("")
      }
      labels <- vapply(i, function(j) {
        paste0(rule_unit_field(rows[j, ]), "=", rows$unit[j])
      }, character(1))
      paste("Source units:", paste(unique(labels), collapse = "; "))
    })
    output$selection_count <- shiny::renderText({
      paste(length(intersect(input$selected, choices())), "selected")
    })
    # Never join a previous run's upload, even if the same file input
    # remains in the browser or a delayed upload arrives after a reset.
    source_id <- shiny::reactive(paste0("source_", revision()))
    output$source_ui <- shiny::renderUI({
      if (!"source_match" %in% drafts()$kind) {
        return(NULL)
      }
      shiny::fileInput(
        ns(source_id()), "Source subset (local CSV or XPT)",
        accept = c(".csv", ".xpt"), width = "100%"
      )
    })
    output$proposals <- shiny::renderUI({
      x <- selected()
      if (is.null(x)) {
        return(shiny::p(class = "text-body-secondary", "No study input."))
      }
      p <- drafts()
      review <- batch()$review
      if (route() == "general" && (NROW(p) || job$state()$stage == "done")) {
        unresolved <- union(
          setdiff(x$line[nzchar(x$text)], p$line),
          attr(batch()$proposals, "unresolved")
        )
        review <- review_lines(x, unresolved, "No confirmed interpretation.")
      }
      shiny::tagList(
        if (!is.null(batch()$error)) {
          shiny::p(class = "text-danger", batch()$error)
        },
        review_summary_ui(ns, batch()$facts, review, p),
        if (is.null(p)) {
          shiny::p("No draft rules.")
        } else {
          shiny::div(
            style = "max-height:25rem;overflow:auto;",
            shiny::checkboxGroupInput(
              ns("selected"), NULL,
              width = "100%",
              choiceNames = lapply(seq_len(nrow(p)), function(i) {
                proposal_label(p[i, ])
              }),
              choiceValues = choices(), selected = character()
            )
          )
        }
      )
    })
    shiny::observeEvent(
      list(
        drafts(), input$selected, input$units, input$reviewer, input$scope_ok,
        input[[source_id()]]
      ),
      {
        report(NULL)
        problem_text("")
      },
      priority = 3
    )
    shiny::observeEvent(input$approve, {
      shiny::req(isTRUE(enabled()), selected(), drafts())
      report(NULL)
      problem_text("")
      tryCatch(
        {
          index <- match(input$selected, choices())
          approved <- confirm_study_rules(
            drafts(), index, input$reviewer, selected()
          )
          timing <- any(approved$rules$kind %in% c("sample_window", "duration"))
          if (timing && !verified_scope()) {
            stop("Verify the scope and time origin for selected rules.")
          }
          needs_unit <- any(nzchar(approved$rules$unit))
          units <- if (needs_unit && one_string(input$units)) {
            key_pairs(trimws(input$units), condition = TRUE)
          } else {
            character()
          }
          source <- if ("source_match" %in% approved$rules$kind) {
            tryCatch(local_source(input[[source_id()]]), error = function(e) {
              stop("Check CSV/XPT format, size, names and optional readers.")
            })
          }
          report(run_enhanced_checks(results_r(), approved, units, source))
        },
        error = function(e) problem_text(conditionMessage(e))
      )
    })
    output$report <- shiny::renderUI({
      if (!is.null(report()) && isTRUE(enabled())) study_report_ui(ns, report())
    })
    download <- function(name, exceptions = FALSE) {
      shiny::downloadHandler(
        filename = paste0("study-", name, ".csv"),
        content = function(path) {
          rows <- shiny::req(report(), isTRUE(enabled()))
          if (exceptions) rows <- attr(rows, "details")
          write_study_csv(rows, path)
        }
      )
    }
    output$audit <- download("rules")
    output$exceptions <- download("exceptions", TRUE)
  })
}
