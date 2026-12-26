#' @noRd
json_text <- function(value, pretty = FALSE) {
  as.character(jsonlite::toJSON(
    value,
    auto_unbox = TRUE, dataframe = "rows", digits = NA, na = "null",
    null = "null", pretty = pretty
  ))
}

#' @noRd
object_schema <- function(properties) {
  list(
    type = "object", additionalProperties = FALSE,
    properties = properties, required = as.list(names(properties))
  )
}

#' @noRd
string_schema <- function(fields) {
  stats::setNames(lapply(fields, function(x) list(type = "string")), fields)
}

#' @noRd
has_fields <- function(x, fields) {
  is.list(x) && length(x) == length(fields) && setequal(names(x), fields)
}

#' Build exactly the body shown for inspection. Never add chat history.
#' @noRd
chat_body <- function(provider, instructions, payload, schema) {
  messages <- list(
    list(role = "system", content = instructions),
    list(role = "user", content = json_text(payload))
  )
  body <- list(model = provider$model, messages = messages, stream = FALSE)
  if (provider$kind == "ollama") {
    body$format <- schema
    body$options <- list(temperature = 0)
  } else {
    if (provider$kind == "openai") body$store <- FALSE
    body$response_format <- if (provider$strict) {
      list(
        type = "json_schema",
        json_schema = list(name = "pmxdchk", strict = TRUE, schema = schema)
      )
    } else {
      body$messages[[1]]$content <- paste(
        instructions, "Use this JSON Schema:", json_text(schema)
      )
      list(type = "json_object")
    }
  }
  body
}

#' @noRd
chat_request <- function(provider, body) {
  req <- httr2::request(provider$url) |>
    httr2::req_body_raw(json_text(body), type = "application/json") |>
    httr2::req_timeout(provider$timeout) |>
    httr2::req_options(followlocation = FALSE, maxfilesize = 1048576L) |>
    httr2::req_error(is_error = function(resp) FALSE)
  local <- httr2::url_parse(provider$url)$hostname
  if (local %in% c("localhost", "127.0.0.1")) {
    req <- httr2::req_options(req, proxy = "")
  }
  key <- provider$key(provider$url)
  if (is.null(key)) {
    return(req)
  }
  if (provider$kind == "azure") {
    httr2::req_headers(req, `api-key` = key, .redact = "api-key")
  } else {
    httr2::req_auth_bearer_token(req, key)
  }
}

#' Parse strings, never paths or URLs supplied by a model.
#' @noRd
chat_response <- function(resp, provider, validate) {
  status <- httr2::resp_status(resp)
  if (status != 200L) {
    stop(sprintf("Model request failed (HTTP %d).", status), call. = FALSE)
  }
  value <- tryCatch(
    {
      bytes <- httr2::resp_body_raw(resp)
      if (length(bytes) > 1048576L) stop("Oversize")
      wrapper <- jsonlite::parse_json(rawToChar(bytes))
      if (provider$kind == "ollama") {
        if (!isTRUE(wrapper$done) || identical(wrapper$done_reason, "length")) {
          stop("Incomplete")
        }
        message <- wrapper$message
      } else {
        choice <- wrapper$choices[[1]]
        if (!identical(choice$finish_reason, "stop")) stop("Incomplete")
        message <- choice$message
      }
      if (!is.null(message$refusal) || !one_string(message$content, 100000)) {
        stop("Refused")
      }
      validate(jsonlite::parse_json(message$content))
    },
    error = function(err) NULL
  )
  if (is.null(value)) {
    stop("The model returned an incomplete or unsupported response.",
      call. = FALSE
    )
  }
  value
}

#' Async requests are used only in Shiny. Do not log raw provider errors.
#' @noRd
send_chat <- function(provider, body, validate, async = FALSE) {
  req <- chat_request(provider, body)
  failed <- function(err) {
    stop("Model connection failed or timed out.", call. = FALSE)
  }
  decode <- function(resp) chat_response(resp, provider, validate)
  if (async) {
    promise <- httr2::req_perform_promise(req, verbosity = 0)
    promises::then(promise, decode, failed)
  } else {
    response <- tryCatch(
      httr2::req_perform(req, verbosity = 0),
      error = failed
    )
    decode(response)
  }
}
