# Fixed teaching examples for adppk_corrupted with its default configuration.
# This file is included in Shinylive only. It has no provider dependency.
example_assistant <- function() {
  entry <- function(n, explanation, next_step, draft_query) {
    list(
      n = n, explanation = explanation, next_step = next_step,
      draft_query = draft_query
    )
  }
  examples <- list(
    "CORE-DOSE-001" = entry(
      1,
      paste(
        "A dose has AMT = 0 and SS = 1. The same row also flags for SS.",
        "These two findings may reflect one dosing event."
      ),
      paste(
        "Check administered amount and input type against the exposure log.",
        "Here II is positive, unlike a constant steady-state input."
      ),
      "Was this a repeated dose or constant input? Please verify AMT, II and SS."
    ),
    "CORE-DOSE-002" = entry(
      1,
      "An amount of 54,000 is 1,000 times a common dose of 54 in this example.",
      "Check for unit conversion or a different regimen before changing AMT.",
      "Could you confirm the original dose, its unit and the conversion to AMT?"
    ),
    "CORE-DOSE-003" = entry(
      1,
      "One ID has samples but no dose event in the analysis dataset.",
      "Check treatment assignment and exposure linkage before assuming a gap.",
      "Was dosing expected for this ID, and is the full exposure history linked?"
    ),
    "CORE-DOSE-007" = entry(
      1,
      "SS = 1, zero AMT and a positive II do not describe constant input.",
      "Review the zero AMT flag on the same row against the intended regimen.",
      "Please confirm the dosing interval, amount and steady-state convention."
    ),
    "CORE-STRUCT-003" = entry(
      1,
      "An event coded 9 cannot be classified by the standard EVID mapping.",
      "Trace the original event code and its intended NONMEM representation.",
      "Which event does code 9 represent and how should it map to EVID?"
    ),
    "CORE-STRUCT-005" = entry(
      2,
      "Two identical rows share a key. One appears at the end of the file.",
      "Trace the join and sample keys before treating a repeat as a duplicate.",
      "Are these rows distinct samples or two copies of one source record?"
    ),
    "CORE-STRUCT-006" = entry(
      9,
      "Nine variables have unexpected missing values, not just nine rows.",
      "Compare baseline availability with the keys used to join covariates.",
      "Were these baseline fields unavailable or lost when records were linked?"
    ),
    "CORE-STRUCT-008" = entry(
      1,
      "One ID reappears in a separate block on a row also flagged as duplicate.",
      "Check how the last row was appended and verify ordering within the ID.",
      "Can you confirm the intended subject grouping and origin of the last row?"
    ),
    "CORE-TIME-001" = entry(
      3,
      "Three rows step backwards in time. One also has a duplicate key.",
      "Compare input order with timestamps and legitimate resets before sorting.",
      "Could you verify the event order, clock origin and any intended resets?"
    ),
    "CORE-TIME-004" = entry(
      2,
      "Two actual times are unusual for their respective nominal visits.",
      "Compare collection times and dose timestamps with the nominal assignments.",
      "Please confirm the sample timestamps, visit labels and time origin."
    ),
    "CORE-OBS-001" = entry(
      1,
      "An observation has MDV = 0 with no DV. A BLQ flag is also present.",
      "Check the censoring convention before changing either MDV or DV.",
      "How should this censored sample be represented for analysis?"
    ),
    "CORE-OBS-002" = entry(
      1,
      "A sample marked BLQ has a numeric value above its reported limit.",
      "Verify the assay result, units, censoring flag and sample-specific LLOQ.",
      "Could you reconcile the BLQ flag with the numeric result and limit?"
    ),
    "CORE-OBS-004" = entry(
      1,
      "A high predose value is on a row that also flags for timing.",
      "Verify sample chronology and prior exposure before inferring carryover.",
      "Please confirm the collection time relative to this and any prior doses."
    ),
    "CORE-OBS-005" = entry(
      1,
      "A dose-normalized result is unusual among samples at its nominal time.",
      "Review dose history, collection time and assay units. Keep the raw result.",
      "Could you verify dose linkage and the original sample result and units?"
    ),
    "CORE-COV-001" = entry(
      1,
      "One ID has two different SEX labels within the analysis dataset.",
      "Compare subject-level demographics and the keys used to merge them.",
      "Could you reconcile the varying SEX labels with the source demographics?"
    ),
    "CORE-COV-002" = entry(
      1,
      "One SEX label maps to more than one SEXN code.",
      "Check the source code list and the within-ID consistency of the labels.",
      "Please confirm the intended mapping between SEX and SEXN."
    ),
    "CORE-COV-004" = entry(
      4,
      "The four values include a negative weight and three high ALTBL results.",
      "Review weight coding separately from the distribution of lab results.",
      "Please verify the weight and lab values, including units and missing codes."
    ),
    "CORE-COV-005" = entry(
      1,
      "A weight of -50 also appears among the distributional outliers.",
      "Check for a placeholder or sign error against the original measurement.",
      "Could you confirm the source weight and whether a missing code was used?"
    )
  )

  review <- function(evidence) {
    value <- examples[[evidence$check_id]]
    if (is.null(value) || value$n != evidence$n_flagged) {
      stop("No matching example.")
    }
    value[c("explanation", "next_step", "draft_query")]
  }
  structure(
    list(version = 1L, mode = "preview", scope = "summary", review = review),
    class = "pmxdchk_assistant"
  )
}
