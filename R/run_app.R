#' Run the Shiny Application
#'
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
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
  ...
) {
  with_golem_options(
    app = shinyApp(
      ui = app_ui,
      server = app_server,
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
