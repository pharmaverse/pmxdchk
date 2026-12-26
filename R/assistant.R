#' Check the review contract before a session starts
#'
#' Providers are trusted R code chosen by the app owner, never by an upload.
#' @noRd
validate_assistant <- function(assistant) {
  if (is.null(assistant)) {
    return(invisible(NULL))
  }
  if (inherits(assistant, "pmxdchk_assistant") && is.list(assistant) &&
        identical(assistant[["version"]], 2L)) {
    hooks <- c(
      "finding_ui", "finding_server", "workspace_ui", "workspace_server"
    )
    valid <- identical(assistant[["mode"]], "model") &&
      identical(assistant[["scope"]], "summary") &&
      all(vapply(assistant[hooks], is.function, logical(1)))
    if (!valid) {
      stop("Expected an offline assistant or a complete model extension.")
    }
    return(invisible(assistant))
  }
  valid <- inherits(assistant, "pmxdchk_assistant") && is.list(assistant) &&
    identical(assistant[["version"]], 1L) &&
    identical(assistant[["scope"]], "summary") &&
    rlang::is_string(assistant[["mode"]]) &&
    assistant$mode %in% c("mock", "preview") &&
    is.function(assistant[["review"]])
  if (!valid) {
    stop("Expected an offline summary-only assistant, extension or NULL.")
  }
  invisible(assistant)
}

#' Accept only plain text in the three advisory fields
#'
#' Rebuild the list to drop any HTML class, attributes or extra fields.
#' @noRd
assistant_draft <- function(assistant, evidence) {
  answer <- assistant$review(evidence)
  fields <- c("explanation", "next_step", "draft_query")
  if (!is.list(answer) || length(answer) != length(fields) ||
        !setequal(names(answer), fields)) {
    stop("Unexpected review fields.")
  }
  lapply(answer[fields], function(value) {
    if (!rlang::is_string(value) || !nzchar(trimws(value)) ||
          nchar(value) > 2000L) {
      stop("Expected short review text.")
    }
    as.vector(value, mode = "character")
  })
}
