#' Data upload module UI
#'
#' Load a delimited NMPK dataset or a built-in example and confirm the canonical
#' variable mapping (auto-guessed, manually overridable).
#'
#' @param id Module id.
#' @return A UI definition.
#' @noRd
mod_data_upload_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      bslib::card_header(ui_step(1, "Load data and map variables")),
      fileInput(
        ns("file"), "NMPK dataset (.csv, .tsv, .txt, .dat)",
        accept = c(".csv", ".txt", ".dat", ".tsv"), width = "100%"
      ),
      div(
        class = "d-flex flex-wrap align-items-center gap-2 mb-3",
        tags$span(class = "text-body-secondary small", "Or try an example:"),
        actionButton(
          ns("example_issues"), "Example with issues",
          class = "btn-sm btn-outline-secondary"
        ),
        actionButton(
          ns("example_clean"), "Reference example",
          class = "btn-sm btn-outline-secondary"
        )
      ),
      uiOutput(ns("map_status")),
      uiOutput(ns("pk_endpoint")),
      uiOutput(ns("map_panel")),
      uiOutput(ns("cov_panel")),
      uiOutput(ns("confirm_ui"))
    )
  )
}

#' Data preview UI
#'
#' Filterable preview of the loaded dataset; shown once data is loaded. Uses the
#' same module id as `mod_data_upload_ui()`.
#'
#' @param id Module id.
#' @return A UI definition.
#' @noRd
mod_data_preview_ui <- function(id) {
  ns <- NS(id)
  bslib::card(
    full_screen = TRUE,
    bslib::card_header("Data preview"),
    conditionalPanel(
      "!output.has_data", ns = ns,
      div(
        class = "text-center text-body-secondary py-5",
        icon("table", class = "fa-2x mb-3"),
        tags$p("The loaded dataset appears here.")
      )
    ),
    conditionalPanel(
      "output.has_data", ns = ns,
      div(
        class = "toolbar mb-2",
        selectizeInput(
          ns("filter_col"), "Filter column",
          choices = NULL, width = "220px",
          options = list(dropdownParent = "body")
        ),
        textInput(ns("filter_val"), "Contains", width = "220px"),
        div(class = "ms-auto", uiOutput(ns("preview_note")))
      ),
      DT::DTOutput(ns("preview"), fill = FALSE)
    )
  )
}

#' Read a delimited NMPK dataset
#'
#' Guesses the delimiter (comma, semicolon, tab, or space) and reads `.`, the
#' NONMEM convention for a null value, as missing. Column types are decided from
#' every value, so a column with a single text value stays character instead of
#' losing that value.
#'
#' @param path Path to the file.
#' @return A tibble with two attributes: `"n_problems"`, the number of rows
#'   that did not have the expected number of fields, and `"renamed"`, the
#'   columns whose name was empty or repeated, under the name they were
#'   given.
#' @noRd
read_nmpk_file <- function(path) {
  raw <- suppressMessages(suppressWarnings(readr::read_delim(
    path,
    delim = NULL, na = c("", "NA", "."), trim_ws = TRUE,
    col_types = readr::cols(.default = readr::col_character())
  )))
  n_problems <- length(unique(readr::problems(raw)$row))
  data <- suppressMessages(readr::type_convert(raw))
  attr(data, "n_problems") <- n_problems
  attr(data, "renamed") <- grep(
    "\\.\\.\\.[0-9]+$", names(data), value = TRUE
  )
  data
}

#' A selection that follows a new guess and keeps the user's changes
#'
#' @param guess The new guess.
#' @param shown The guess the selection was last filled from.
#' @param now The selection as the user left it.
#' @return `guess` without what the user removed from `shown`, followed by
#'   what the user added to it.
#' @noRd
follow_guess <- function(guess, shown, now) {
  union(setdiff(guess, setdiff(shown, now)), setdiff(now, shown))
}

#' Data upload module server
#'
#' @param id Module id.
#' @return Reactives for the confirmed dataset, pending mapping changes
#'   and the built-in example with its original mapping and covariates.
#' @noRd
mod_data_upload_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    loaded <- reactiveVal(NULL)
    confirmed <- reactiveVal(NULL)
    load_data <- function(data, name, issues_example = FALSE) {
      confirmed(NULL)
      updateSelectInput(session, "dv_scale", selected = "linear")
      loaded(list(
        data = tibble::as_tibble(data), name = name,
        issues_example = issues_example
      ))
    }

    observeEvent(input$file, {
      data <- tryCatch(
        read_nmpk_file(input$file$datapath),
        error = function(e) NULL
      )
      if (is.null(data) || ncol(data) < 2) {
        showNotification(
          "Could not read this file as a delimited text dataset.",
          type = "error"
        )
        return()
      }
      if (!nrow(data)) {
        showNotification(
          "File not loaded: the dataset has no data rows.",
          type = "error"
        )
        return()
      }
      if (attr(data, "n_problems") > 0) {
        showNotification(
          sprintf(
            paste(
              "%d row(s) did not have the same number of fields as the",
              "header. Check the delimiter and the affected rows."
            ),
            attr(data, "n_problems")
          ),
          type = "warning", duration = NULL
        )
      }
      if (length(attr(data, "renamed")) > 0) {
        showNotification(
          paste0(
            "Column names that were empty or used more than once were ",
            "renamed: ", paste(attr(data, "renamed"), collapse = ", "), "."
          ),
          type = "warning", duration = NULL
        )
      }
      load_data(data, input$file$name)
    })
    observeEvent(input$example_clean, {
      load_data(pmxdchk::adppk_example, "adppk_example (built-in)")
    })
    observeEvent(input$example_issues, {
      load_data(
        pmxdchk::adppk_corrupted, "adppk_corrupted (built-in)",
        issues_example = TRUE
      )
    })

    raw <- reactive({
      req(loaded())
      loaded()$data
    })

    output$has_data <- reactive(!is.null(loaded()))
    outputOptions(output, "has_data", suspendWhenHidden = FALSE)

    guesses <- reactive(guess_mapping(names(raw())))

    core_vars <- c("ID", "TIME", "EVID", "MDV", "DV", "AMT")

    current_mapping <- reactive({
      canon <- names(nmpk_var_dictionary())
      m <- vapply(
        canon, function(x) input[[paste0("map_", x)]] %||% NA_character_,
        character(1)
      )
      if (all(is.na(m))) {
        return(guesses())
      }
      m <- m[!is.na(m) & m != ""]
      m[m %in% names(raw())]
    })

    outcome_types <- reactive({
      if (length(reused())) return(character())
      event_input(mapped())$types
    })
    output$pk_endpoint <- renderUI({
      types <- outcome_types()
      if (length(types) < 2) return(NULL)
      selectInput(
        ns("pk_ytype"), "PK observation type (YTYPE)",
        choices = c("Select a PK endpoint" = "", types), selected = ""
      )
    })
    pk_type <- reactive({
      if (length(outcome_types()) < 2) return(NULL)
      input$pk_ytype %||% ""
    })
    scale_dv <- reactive(input$dv_scale %||% "linear")
    selection <- reactive({
      if (length(reused())) return(NULL)
      tryCatch(event_input(mapped(), pk_type()), error = function(e) NULL)
    })
    derive_evid <- reactive({
      !"EVID" %in% c(names(guesses()), names(current_mapping())) &&
        !is.null(selection()$events)
    })
    derive_mdv <- reactive({
      !"MDV" %in% c(names(guesses()), names(current_mapping())) &&
        ("EVID" %in% names(current_mapping()) || derive_evid())
    })
    core_missing <- reactive({
      available <- c(
        names(current_mapping()), if (derive_evid()) "EVID",
        if (derive_mdv()) "MDV"
      )
      setdiff(core_vars, available)
    })
    reused <- reactive({
      cm <- current_mapping()
      unique(cm[duplicated(cm)])
    })
    mapping_ok <- reactive(length(core_missing()) == 0 && !is.null(selection()))

    observeEvent(raw(), {
      updateTextInput(session, "filter_val", value = "")
      updateSelectizeInput(
        session, "filter_col",
        choices = c("(all columns)" = "", names(raw())),
        selected = "", server = FALSE
      )
    })

    filtered <- reactive({
      req(raw())
      d <- raw()
      col <- input$filter_col %||% ""
      val <- tolower(input$filter_val %||% "")
      if (!nzchar(val)) {
        return(d)
      }
      cols <- if (col %in% names(d)) col else names(d)
      hit <- rep(FALSE, nrow(d))
      for (name in cols) {
        hit <- hit | grepl(val, tolower(as.character(d[[name]])), fixed = TRUE)
        if (all(hit)) break
      }
      d[hit, , drop = FALSE]
    })
    preview_data <- reactive(dplyr::slice_head(filtered(), n = 500))

    output$preview <- DT::renderDT(
      {
        DT::datatable(
          preview_data(),
          extensions = "Buttons",
          class = "compact nowrap",
          options = list(
            scrollX = TRUE,
            scrollY = "55vh",
            scrollCollapse = TRUE,
            pageLength = 50,
            dom = "Brtip",
            buttons = list("colvis")
          ),
          rownames = FALSE
        )
      }
    )

    output$map_status <- renderUI({
      if (is.null(loaded())) {
        return(ui_notice(
          "Upload a NONMEM-style or ADPPK dataset, or load an example."
        ))
      }
      cm <- current_mapping()
      n_core <- sum(core_vars %in% names(cm))
      missing <- core_missing()
      badges <- div(
        class = "d-flex flex-wrap align-items-center gap-1 mb-2",
        tags$strong(loaded()$name),
        tags$span(
          class = "text-body-secondary me-2",
          sprintf(
            "%s rows \u00b7 %d columns",
            format(nrow(raw()), big.mark = ","), ncol(raw())
          )
        ),
        ui_badge(
          paste0("core variables ", n_core, "/", length(core_vars)),
          if (n_core == length(core_vars)) "success" else "warning"
        ),
        ui_badge(paste0("optional ", length(cm) - n_core, " mapped"))
      )
      status <- if (length(reused()) > 0) {
        ui_notice(
          paste0(
            "A column can be mapped only once. Used more than once: ",
            paste(reused(), collapse = ", "), "."
          ),
          "warning"
        )
      } else if (is.null(selection())) {
        ui_notice("Confirm PK YTYPE and check event coding.", "warning")
      } else if (length(missing) > 0) {
        ui_notice(
          paste0(
            "Core variables not yet mapped: ",
            paste(missing, collapse = ", "), "."
          ),
          "warning"
        )
      } else if (pending()) {
        ui_notice(
          paste(
            "Mapping, endpoint, DV scale or covariates changed.",
            "Checks use the confirmed settings until you",
            "update them below."
          ),
          "warning"
        )
      } else if (derive_evid() || derive_mdv()) {
        ui_notice(
          paste0(
            if (!is.null(confirmed())) "Mapping confirmed. ",
            if (derive_evid()) "EVID inferred from separate AMT and DV rows. ",
            if (derive_mdv()) {
              "MDV derived from EVID: 0 for observations, 1 otherwise. "
            },
            "CORE-STRUCT-001 will flag the missing source fields."
          ),
          "warning"
        )
      } else if (!is.null(confirmed())) {
        ui_notice(
          "Mapping confirmed. Run the checks below.", "success"
        )
      } else {
        ui_notice(
          "All core variables were matched. Review the mapping and confirm.",
          "info"
        )
      }
      tagList(badges, status)
    })

    output$confirm_ui <- renderUI({
      req(raw())
      first <- is.null(confirmed())
      btn <- actionButton(
        ns("confirm"),
        if (first) "Confirm mapping" else "Update mapping",
        class = if (first || pending()) {
          "btn-primary"
        } else {
          "btn-outline-primary"
        }
      )
      if (!mapping_ok()) {
        btn$attribs$disabled <- "disabled"
      }
      div(class = "mt-3", btn)
    })

    output$preview_note <- renderUI({
      req(raw())
      tags$small(
        class = "text-muted",
        if (nrow(filtered()) < nrow(raw())) {
          sprintf(
            "Showing %d of %d matching rows (%d rows in the dataset).",
            nrow(preview_data()), nrow(filtered()), nrow(raw())
          )
        } else {
          sprintf(
            "Showing the first %d of %d rows.",
            nrow(preview_data()), nrow(raw())
          )
        }
      )
    })

    map_groups <- list(
      "Core" = core_vars,
      "Timing" = c("NTIME", "TAD", "VISIT"),
      "Dosing" = c(
        "CMT", "RATE", "DUR", "II", "ADDL", "SS", "DVID", "ROUTE",
        "DRUGID", "PLANAMT"
      ),
      "Occasion / period" = c("OCC", "DOSNO", "PERIOD"),
      "Study and subject" = c("STUDYID", "USUBJID"),
      "Flags and labels" = c(
        "BLQ", "LLOQ", "EXCL", "EXCLRSN", "ANALYTE", "YTYPE"
      ),
      "Standard covariates" = c("AGE", "WT", "HT", "CRCL", "BMI", "SEX", "RACE")
    )

    output$map_panel <- renderUI({
      req(raw())
      cols <- names(raw())
      g <- guesses()
      labels <- nmpk_var_labels()
      make_select <- function(canon) {
        selectizeInput(
          ns(paste0("map_", canon)),
          label = paste0(canon, " \u2014 ", labels[[canon]]),
          choices = c("(none)" = "", cols),
          selected = if (canon %in% names(g)) unname(g[canon]) else "",
          options = list(dropdownParent = "body")
        )
      }
      panels <- lapply(names(map_groups), function(gname) {
        vars <- map_groups[[gname]]
        body <- do.call(
          bslib::layout_columns,
          c(list(col_widths = 6), lapply(vars, make_select))
        )
        title <- sprintf(
          "%s (%d of %d matched)", gname, sum(vars %in% names(g)), length(vars)
        )
        bslib::accordion_panel(
          title, body,
          if (gname == "Core") {
            selectInput(
              ns("dv_scale"), "Input DV scale (LLOQ on linear scale)",
              choices = c(
                "Linear" = "linear", "Natural log" = "log", "Log10" = "log10"
              )
            )
          },
          value = gname
        )
      })
      open <- if (all(core_vars %in% names(g))) FALSE else "Core"
      do.call(
        bslib::accordion,
        c(panels, list(open = open, multiple = TRUE))
      )
    })

    # A column that carries a canonical name but was mapped to nothing must not
    # be read as that variable.
    ignored <- reactive({
      canon <- names(nmpk_var_dictionary())
      setdiff(intersect(canon, names(raw())), names(current_mapping()))
    })
    mapped <- reactive(apply_mapping(raw(), current_mapping(), ignored()))
    cov_guess <- reactive(guess_covariates(mapped()))
    cov_types <- c(
      continuous = "Continuous", categorical = "Categorical",
      time_varying = "Time-varying (among the continuous)"
    )

    cov_choices <- reactive({
      standard <- c("AGE", "WT", "HT", "CRCL", "BMI", "SEX", "RACE")
      setdiff(names(mapped()), setdiff(names(nmpk_var_dictionary()), standard))
    })

    # The guess the covariate inputs were last filled from; NULL until those
    # of a newly loaded dataset are drawn.
    cov_shown <- reactiveVal(NULL)
    observeEvent(raw(), cov_shown(NULL), priority = 10)

    # Drawn once per dataset: drawing them again would discard what the user
    # chose.
    output$cov_panel <- renderUI({
      req(raw())
      guess <- isolate(cov_guess())
      choices <- isolate(cov_choices())
      inputs <- lapply(names(cov_types), function(type) {
        selectizeInput(
          ns(paste0("cov_", type)), cov_types[[type]],
          choices = choices, selected = guess[[type]], multiple = TRUE,
          width = "100%", options = list(dropdownParent = "body")
        )
      })
      bslib::accordion(
        open = FALSE,
        bslib::accordion_panel(
          tagList("Covariates ", textOutput(ns("cov_count"), inline = TRUE)),
          helpText(
            "Guessed from the column names and values. The covariate checks ",
            "look at these columns only; add the ones that are missing."
          ),
          inputs,
          value = "covariates"
        )
      )
    })

    # A change of the mapping changes the guess. The inputs follow it and keep
    # what the user added or removed.
    observeEvent(cov_guess(), {
      guess <- cov_guess()
      shown <- cov_shown()
      cov_shown(guess)
      if (is.null(shown)) {
        return()
      }
      for (type in names(cov_types)) {
        id <- paste0("cov_", type)
        now <- if (id %in% names(input)) input[[id]] else shown[[type]]
        updateSelectizeInput(
          session, id,
          choices = cov_choices(),
          selected = follow_guess(guess[[type]], shown[[type]], now)
        )
      }
    })

    # The inputs once they exist (an emptied one is NULL), the guess before.
    current_covariates <- reactive({
      guess <- cov_guess()
      shown <- paste0("cov_", names(cov_types)) %in% names(input)
      if (!all(shown)) {
        return(guess)
      }
      lapply(stats::setNames(nm = names(cov_types)), function(type) {
        intersect(input[[paste0("cov_", type)]], names(mapped()))
      })
    })

    output$cov_count <- renderText({
      cov <- current_covariates()
      sprintf(
        "(%d continuous, %d categorical, %d time-varying)",
        length(cov$continuous), length(cov$categorical),
        length(intersect(cov$time_varying, cov$continuous))
      )
    })

    # What was confirmed, to tell when the inputs have moved on from it.
    applied <- reactiveVal(NULL)
    pending <- reactive({
      was <- applied()
      if (is.null(confirmed()) || is.null(was)) {
        return(FALSE)
      }
      now <- current_covariates()[names(was$covariates)]
      !identical(was$mapping, current_mapping()) ||
        !identical(was$pk_ytype, pk_type()) ||
        !identical(was$scale, scale_dv()) ||
        !all(mapply(setequal, was$covariates, now))
    })

    observeEvent(input$confirm, {
      req(mapping_ok())
      candidate <- tryCatch(
        prepare_dataset(
          raw(), current_mapping(), loaded()$name,
          covariates = current_covariates(),
          ignore = ignored(), pk_ytype = pk_type(), dv_scale = scale_dv()
        ),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      req(candidate)
      applied(list(
        mapping = current_mapping(), covariates = current_covariates(),
        pk_ytype = pk_type(), scale = scale_dv()
      ))
      confirmed(candidate)
    })

    # Trust the load event, never a user-supplied filename or column names.
    original_example <- reactive({
      was <- applied()
      preset <- isTRUE(loaded()$issues_example) && !is.null(confirmed())
      if (!preset || pending()) {
        return(FALSE)
      }
      expected <- cov_guess()[names(was$covariates)]
      identical(was$mapping, guesses()) && is.null(was$pk_ytype) &&
        identical(was$scale, "linear") &&
        all(mapply(setequal, was$covariates, expected))
    })
    list(
      confirmed = reactive(confirmed()), pending = pending,
      original_example = original_example
    )
  })
}
