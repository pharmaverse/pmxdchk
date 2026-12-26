#' Run the Shiny Application
#'
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
#' @param assistant Optional trusted review provider, supplied by name. The
#'   default (`NULL`) runs the app without any assistant. To enable the
#'   experimental extension, install the separate pmxdchk.ai package and
#'   pass its `ai_mock()` result for offline use, or an explicitly configured
#'   model provider. The extension can process study data and documents.
#'   Only use trusted code and approved destinations. No provider
#'   participates in [run_nmpk_checks()].
#' @inheritParams shiny::shinyApp
#'
#' @return A Shiny app object. Printing it, as happens when the call is made at
#'   the console, runs the app.
#' @export
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
run_app <- function(
  onStart = NULL,
  options = list(),
  enableBookmarking = NULL,
  uiPattern = "/",
  ...,
  assistant = NULL
) {
  validate_assistant(assistant)
  with_golem_options(
    app = shinyApp(
      ui = function(request) app_ui(request, assistant),
      server = function(input, output, session) {
        app_server(input, output, session, assistant)
      },
      onStart = function() {
        raise_upload_limit()
        if (!is.null(onStart)) onStart()
      },
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}

#' Raise the upload size limit while the app runs
#'
#' Shiny's 5 MB default is smaller than many pooled NMPK datasets. A limit the
#' user has set is left alone; the option is unset again when the app stops.
#'
#' @return Called for its side effect.
#' @noRd
raise_upload_limit <- function() {
  if (is.null(getOption("shiny.maxRequestSize"))) {
    options(shiny.maxRequestSize = 500 * 1024^2)
    onStop(function() options(shiny.maxRequestSize = NULL))
  }
}
