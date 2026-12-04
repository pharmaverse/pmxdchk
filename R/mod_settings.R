#' Numeric input of one threshold, with a help tooltip
#'
#' @param ns Namespace function of the module.
#' @param spec One element of `threshold_specs()`.
#' @return A `numericInput` tag. A threshold flagged `percent` is shown as a
#'   percentage.
#' @noRd
threshold_input <- function(ns, spec) {
  scale <- if (spec$percent) 100 else 1
  numericInput(
    ns(spec$name),
    tagList(
      spec$label, " ",
      bslib::tooltip(
        icon("circle-question"),
        paste0(spec$help, " Default ", scale * spec$default, ".")
      )
    ),
    value = scale * spec$default,
    min = spec$min, max = if (spec$percent) 100 else NA, step = spec$step
  )
}

#' Settings module UI
#'
#' One input per threshold declared in `threshold_specs()`; the less used ones
#' are folded away.
#'
#' @param id Module id.
#' @return A UI definition.
#' @noRd
mod_settings_ui <- function(id) {
  ns <- NS(id)
  specs <- threshold_specs()
  advanced <- vapply(specs, function(s) s$advanced, logical(1))
  grid <- function(specs) {
    do.call(
      bslib::layout_column_wrap,
      c(
        list(width = "260px", fill = FALSE),
        lapply(specs, function(s) threshold_input(ns, s))
      )
    )
  }
  tagList(
    grid(specs[!advanced]),
    tags$details(
      tags$summary(class = "text-body-secondary small mb-2", "More thresholds"),
      grid(specs[advanced])
    )
  )
}

#' Settings module server
#'
#' @param id Module id.
#' @return A reactive returning the thresholds list. An input that has not been
#'   shown yet gives the default; an emptied input gives `NA`, which
#'   [run_nmpk_checks()] refuses.
#' @noRd
mod_settings_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    reactive({
      specs <- threshold_specs()
      values <- lapply(specs, function(s) {
        value <- input[[s$name]]
        if (is.null(value)) {
          s$default
        } else if (s$percent) {
          value / 100
        } else {
          value
        }
      })
      stats::setNames(values, vapply(specs, function(s) s$name, character(1)))
    })
  })
}
