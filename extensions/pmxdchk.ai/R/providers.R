#' Configure a model for optional review
#'
#' `r lifecycle::badge("experimental")`
#'
#' The constructors do not send a request. A deployment ceiling and separate
#' document permission limit what the reviewer can approve. Use a trusted
#' service, a model that supports JSON responses and a private R session.
#' A loopback address alone is not proof that a service runs offline.
#'
#' @param model Model identifier or Azure deployment name.
#' @param endpoint For Ollama, a loopback origin; for Azure, the resource
#'   origin; for a compatible service, the full chat completions URL.
#' @param api_key Server-side credential. Prefer the default environment
#'   lookup for hosted services. Never store provider objects in files.
#' @param max_scope Deployment ceiling: `"summary"`, `"flagged"` (up to ten
#'   flagged rows), or `"subject"` (one ID, at most 15 rows). Higher levels
#'   include lower levels. See [build_ai_evidence()].
#' @param documents Allow separately approved study excerpts. Off by default.
#' @param timeout Maximum request duration in seconds, from 1 to 300.
#' @param strict For a compatible endpoint, request JSON Schema rather
#'   than JSON object mode. Results are always checked locally.
#' @return A versioned provider for [ai_review()], [extract_study_facts()],
#'   [extract_study_rules()] or [pmxdchk::run_app()]. Configuration does
#'   not enable review by default.
#' @export
#' @examples
#' p <- ai_ollama("local-model")
#' if (interactive()) pmxdchk::run_app(assistant = p)
#' ai_custom("test", "http://127.0.0.1:8080/v1/chat/completions")
ai_ollama <- function(model, endpoint = "http://127.0.0.1:11434",
                      max_scope = "summary", documents = FALSE, timeout = 90) {
  model_provider(
    "ollama", model, endpoint, NULL, max_scope, documents, timeout, TRUE
  )
}

#' @rdname ai_ollama
#' @export
ai_openai <- function(model, api_key = Sys.getenv("OPENAI_API_KEY"),
                      max_scope = "summary", documents = FALSE, timeout = 90) {
  model_provider(
    "openai", model, "https://api.openai.com", api_key,
    max_scope, documents, timeout, TRUE
  )
}

#' @rdname ai_ollama
#' @export
ai_azure <- function(model, endpoint = Sys.getenv("AZURE_OPENAI_ENDPOINT"),
                     api_key = Sys.getenv("AZURE_OPENAI_API_KEY"),
                     max_scope = "summary", documents = FALSE, timeout = 90) {
  model_provider(
    "azure", model, endpoint, api_key, max_scope, documents, timeout, TRUE
  )
}

#' @rdname ai_ollama
#' @export
ai_custom <- function(model, endpoint, api_key = NULL,
                      max_scope = "summary", documents = FALSE,
                      timeout = 90, strict = FALSE) {
  model_provider(
    "custom", model, endpoint, api_key, max_scope, documents, timeout, strict
  )
}

#' @noRd
one_string <- function(x, max_length = 2000L) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x)) &&
    nchar(x) <= max_length
}

#' @noRd
one_bool <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)

#' @noRd
model_url <- function(kind, endpoint) {
  if (!one_string(endpoint, 500) ||
    !grepl(
      "^https?://[A-Za-z0-9.-]+(:[0-9]+)?(/[A-Za-z0-9._~/-]*)?$",
      endpoint
    )) {
    stop("Use an HTTP(S) endpoint without credentials, query or fragment.")
  }
  url <- httr2::url_parse(endpoint)
  local <- url$hostname %in% c("localhost", "127.0.0.1")
  if (!local && url$scheme != "https") stop("Remote endpoints require HTTPS.")
  if (kind != "custom" && !identical(url$path, "/")) {
    stop("Specify only the service origin.")
  }
  if (kind == "ollama" && !local) {
    stop("Ollama must use a loopback endpoint.")
  }
  azure <- "^https://[A-Za-z0-9-]+[.](openai|services[.]ai)[.]azure[.]com/?$"
  if (kind == "azure" && !grepl(azure, endpoint)) {
    stop("Expected an Azure OpenAI resource origin.")
  }
  if (kind == "custom") {
    return(endpoint)
  }
  paste0(sub("/$", "", endpoint), switch(kind,
    openai = "/v1/chat/completions",
    azure = "/openai/v1/chat/completions",
    ollama = "/api/chat"
  ))
}

#' Keep the credential out of display fields and request payloads.
#' @noRd
credential_reader <- function(value, destination) {
  force(value)
  force(destination)
  function(url) {
    if (!identical(url, destination)) stop("Provider destination changed.")
    value
  }
}

#' @noRd
model_provider <- function(kind, model, endpoint, api_key, max_scope,
                           documents, timeout, strict) {
  url <- model_url(kind, endpoint)
  if (!one_string(model, 128) || grepl("[[:cntrl:][:space:]]", model)) {
    stop("Specify one model or deployment name.")
  }
  if (kind == "ollama" && grepl("(:|-|/)cloud$", model, ignore.case = TRUE)) {
    stop("Use a local Ollama model, not a cloud alias.")
  }
  if (!is.null(api_key) || kind %in% c("openai", "azure")) {
    if (!one_string(api_key, 4096) || grepl("[[:cntrl:]]", api_key)) {
      stop("Configure the server-side API key before creating this provider.")
    }
  }
  if (!one_string(max_scope) || !max_scope %in% evidence_scopes() ||
        !one_bool(documents) || !one_bool(strict)) {
    stop("Invalid scope, documents or strict setting.")
  }
  if (!is.numeric(timeout) || length(timeout) != 1L ||
        !is.finite(timeout) || timeout < 1 || timeout > 300) {
    stop("Use a timeout of 1 to 300 seconds.")
  }
  structure(
    list(
      version = 2L, mode = "model", scope = "summary", kind = kind,
      model = model, url = url, key = credential_reader(api_key, url),
      max_scope = max_scope, documents = documents, strict = strict,
      timeout = timeout, finding_ui = mod_model_ui,
      finding_server = mod_model_server, workspace_ui = mod_workspace_ui,
      workspace_server = mod_workspace_server
    ),
    class = c("pmxdchk_model", "pmxdchk_assistant")
  )
}

#' @export
#' @noRd
print.pmxdchk_model <- function(x, ...) {
  cat("Review provider:", x$kind, "/", x$model, "\n",
    "Endpoint:", x$url, "\n",
    "Maximum scope:", x$max_scope, "| Documents:", x$documents, "\n",
    sep = " "
  )
  invisible(x)
}
