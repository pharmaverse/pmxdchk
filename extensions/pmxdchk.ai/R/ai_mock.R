#' Create a deterministic offline review provider
#'
#' `r lifecycle::badge("experimental")`
#'
#' The mock uses templates, not a model. It needs no credentials, external
#' service or persistent storage. Pass it explicitly to [ai_review()] or
#' [pmxdchk::run_app()]. Installing this package enables nothing by itself.
#'
#' @return A version 1 `pmxdchk_assistant` with mode `"mock"`, scope
#'   `"summary"` and a review function accepting only a finding summary.
#' @export
#' @examples
#' provider <- ai_mock()
#' if (interactive()) {
#'   pmxdchk::run_app(assistant = provider)
#' }
ai_mock <- function() {
  structure(
    list(
      version = 1L, mode = "mock", scope = "summary", review = mock_review,
      workspace_ui = mod_workspace_ui, workspace_server = mod_workspace_server
    ),
    class = "pmxdchk_assistant"
  )
}

#' One verification target per rule, without assuming a root cause
#' @noRd
query_target <- function(id) {
  switch(id,
    "CORE-STRUCT-001" = "required variable mapping and any derivations",
    "CORE-STRUCT-002" = "source formats, units and missing-value codes",
    "CORE-STRUCT-003" = "event classification against the source event log",
    "CORE-STRUCT-005" = "record keys, replicate samples and join cardinality",
    "CORE-STRUCT-006" = "required values for each event type",
    "CORE-STRUCT-007" = "reset intent and period boundaries for EVID 4",
    "CORE-STRUCT-008" = "subject grouping and original event order",
    "CORE-TIME-001" = "event sequence, time origin and any intended resets",
    "CORE-TIME-002" = "order of events recorded at the same time",
    "CORE-TIME-003" = "time origin and intended predose sampling",
    "CORE-TIME-004" = "sample timestamps, nominal times and time units",
    "CORE-TIME-005" = "TAD origin, product and most recent dose start",
    "CORE-DOSE-001" = "administered amount, units and event type",
    "CORE-DOSE-002" = "dose level, unit conversion and loading regimen",
    "CORE-DOSE-003" = "treatment assignment and exposure record linkage",
    "CORE-DOSE-004" = "sample collection, censoring and assay results",
    "CORE-DOSE-005" = "additional dose count and interdose interval",
    "CORE-DOSE-006" = "infusion amount, rate, duration and units",
    "CORE-DOSE-007" = "steady-state coding, dosing interval and input type",
    "CORE-DOSE-008" = "dose reference, units and documented adjustments",
    "CORE-OBS-001" = "observation eligibility, DV and MDV derivations",
    "CORE-OBS-002" = "censoring convention, assay limit and reported value",
    "CORE-OBS-003" = "sample sequence and intervening censored results",
    "CORE-OBS-004" = "collection time relative to current and prior doses",
    "CORE-OBS-005" = "assay results, dose history, units and sample timing",
    "CORE-OBS-006" = "planned sampling and availability of evaluable samples",
    "CORE-OBS-007" = "comparison group size and secondary review cutoff",
    "CORE-COV-001" = "baseline definition and within-subject derivation",
    "CORE-COV-002" = "code list and corresponding text labels",
    "CORE-COV-003" = "source text length and possible truncation",
    "CORE-COV-004" = "covariate values, units and population context",
    "CORE-COV-005" = "source measurement, units and derivation",
    "CORE-COV-006" = "measurement sequence, elapsed time and units",
    "CORE-CMP-001" = "compartment assignments by event type",
    "CORE-CMP-002" = "analyte and DVID crosswalk",
    "CORE-CMP-003" = "analyte-specific units and expected scale differences",
    "CORE-OCC-001" = "occasion boundaries and the time origin in each period",
    "CORE-INT-001" = "subject identifier crosswalk across studies",
    "CORE-INT-002" = "study-specific code lists and pooled recoding",
    "CORE-INT-003" = "study populations, dosing, sampling and unit conversions",
    "CORE-MR-001" = "exclusion indicators and corresponding reasons",
    "source records and applicable derivations"
  )
}

#' Use the check's own unit and distinguish overlap from causation
#' @noRd
mock_review <- function(evidence) {
  e <- evidence
  related <- e$related
  context <- if (nrow(related) && related$shared_rows[1] > 0L) {
    paste("Compare the rows also flagged by", related$check_id[1], "first.")
  } else if (nrow(related)) {
    paste0(
      related$check_id[1],
      " shares IDs but no flagged row was matched. Verify linkage separately."
    )
  } else {
    "No overlapping flag is documented in the available rows or IDs."
  }
  list(
    explanation = sprintf(
      "%s flagged %d %s%s. %s",
      e$title, e$n_flagged, e$unit, if (e$n_flagged == 1L) "" else "s",
      context
    ),
    next_step = e$guidance,
    draft_query = sprintf(
      "%s: Could you verify the %s and confirm whether a correction is needed?",
      e$check_id, query_target(e$check_id)
    )
  )
}
