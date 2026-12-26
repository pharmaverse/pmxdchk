#' Summarize the evidence for one flagged check
#'
#' `r lifecycle::badge("experimental")`
#'
#' A read-only interface for review tools. The rule, title,
#' guidance, unit and default severity come from the check registry. Only
#' the predefined lower priority of auxiliary duplicate events can override
#' the default. Only counts leave the matching step. The result has
#' no dataset attributes, file name, row numbers, identifiers or messages.
#' Counts, including small cells, may still be sensitive.
#'
#' @param findings The original result of [run_nmpk_checks()].
#' @param check_id One check ID with status `"flag"`.
#' @return A plain list with schema `version`, `scope` (`"summary"`), check
#'   metadata, `n_flagged` in the check's own unit, and a `related` data frame.
#'   The latter counts distinct shared flagged rows and nonblank ID values
#'   for other flags. Shared IDs need not identify unique people. Zero means
#'   no documented overlap, not that a relationship is ruled out.
#' @export
#' @examples
#' findings <- run_nmpk_checks(adppk_corrupted)
#' review_evidence(findings, "CORE-DOSE-001")
review_evidence <- function(findings, check_id) {
  registry <- check_registry()
  results <- attr(findings, "results", exact = TRUE)
  flagged <- intersect(
    names(registry), findings$check_id[findings$status %in% "flag"]
  )
  flagged <- flagged[vapply(flagged, function(id) {
    r <- results[[id]]
    identical(r$status, "flag") && identical(r$check_id, id) &&
      identical(registry[[id]]$kind, "check")
  }, logical(1))]
  if (!rlang::is_string(check_id) || !check_id %in% flagged) {
    stop("Select one flagged check from the original findings.")
  }

  spec <- registry[[check_id]]
  result <- results[[check_id]]
  if (check_id == "CORE-STRUCT-005" && identical(result$severity, "Medium")) {
    spec$severity <- "Medium"
  }
  rows <- function(r) r$flagged_records[[".rowid"]]
  ids <- function(r) {
    x <- known_ids(r$subjects)
    x[!is.na(x)]
  }
  others <- setdiff(flagged, check_id)
  overlap <- function(keys) {
    target <- keys(result)
    vapply(others, function(id) {
      length(intersect(target, keys(results[[id]])))
    }, integer(1), USE.NAMES = FALSE)
  }
  related <- data.frame(
    check_id = others, shared_rows = overlap(rows), shared_ids = overlap(ids)
  )
  related <- related[related$shared_rows + related$shared_ids > 0, ]
  related <- related[order(-related$shared_rows, -related$shared_ids), ]
  rownames(related) <- NULL

  list(
    version = 1L, scope = "summary", check_id = spec$id, title = spec$title,
    severity = spec$severity, rule = spec$rule, guidance = spec$guidance,
    n_flagged = as.integer(result$n_flagged), unit = spec$unit,
    related = related
  )
}
