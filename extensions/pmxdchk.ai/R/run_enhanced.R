#' Run the approved study checks separately from public core checks
#'
#' `r lifecycle::badge("experimental")`
#'
#' A rule is a narrow assertion about selected records, not a conclusion
#' about the study. No provider is called. Missing prerequisites, ambiguous
#' matches and unconfirmed units are not counted as passing findings.
#'
#' @param findings Original [pmxdchk::run_nmpk_checks()] output.
#' @param approved A set of rules from [confirm_study_rules()].
#' @param units Named character vector of locally verified analysis units.
#'   For example, `c(AMT = "mg", TIME = "h", DUR = "h")`. For a duration
#'   rule, DUR also attests to the units of the AMT/RATE quotient. Use
#'   TIME for change gaps, baseline windows, LOCF and washout.
#' @param source Optional local data frame for one-to-one source matching.
#'   Supply only source records expected to map to the selected analysis
#'   population, with expected exclusions already adjudicated.
#' @return A data frame of separate study checks with status (`pass`, `flag`,
#'   `skip`, `review`), counts, reasons, provenance and human approval.
#'   The `"details"` attribute holds exceptions with 1-based analysis and
#'   source row numbers. Analysis rows refer to the original input before
#'   endpoint selection. A flag takes precedence over any additional rows
#'   requiring manual review. Core findings are never modified.
#' @export
#' @examples
#' doc <- "Dose 100 mg"
#' p <- propose_study_rule(doc, 1, "dose", "100", unit = "mg")
#' a <- confirm_study_rules(p, 1, "reviewer", doc)
#' f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
#' run_enhanced_checks(f, a, units = c(AMT = "mg"))
run_enhanced_checks <- function(findings, approved, units = character(),
                                source = NULL) {
  if (!inherits(approved, "pmxdchk_confirmed_rules") ||
        !identical(approved$checksum, fingerprint(approved$rules))) {
    stop("Review and confirm the rules before running them.")
  }
  dataset <- attr(findings, "dataset", exact = TRUE)
  if (!inherits(dataset, "pmxdchk_dataset")) stop("Supply original findings.")
  bad_source <- !is.data.frame(source) || anyDuplicated(names(source))
  if (!is.null(source) && bad_source) {
    stop("Supply a local source table with unique field names.")
  }
  if (length(units) && (!is.character(units) || is.null(names(units)) ||
                          anyDuplicated(names(units)) || anyNA(units))) {
    stop("Invalid units.")
  }
  rules <- approved$rules
  rules$rule_id <- sprintf("R%03d", seq_len(nrow(rules)))
  checks <- lapply(seq_len(nrow(rules)), function(i) {
    r <- rules[i, ]
    value <- tryCatch(
      study_check(r, dataset, attr(findings, "study_type"), units, source),
      error = function(e) {
        rule_gap("Evaluation failed. Verify inputs and rule.", "review")
      }
    )
    if (!uses_raw_input(r) && nrow(value$details)) {
      rows <- value$details$dataset_row
      value$details$dataset_row <- dataset$data[[".rowid"]][rows]
    }
    value$details$rule_id <- rep(r$rule_id, nrow(value$details))
    value
  })
  totals <- do.call(rbind, lapply(checks, `[[`, "summary"))
  details <- do.call(rbind, lapply(checks, `[[`, "details"))
  result <- data.frame(
    rules[c("rule_id", "check_id", "kind")], totals,
    rules[setdiff(names(rules), c("rule_id", "check_id", "kind"))],
    row.names = NULL
  )
  attr(result, "details") <- details
  result
}

#' @noRd
rule_gap <- function(note, status = "skip") {
  list(
    summary = data.frame(
      status = status, n_assessed = 0L, n_flagged = 0L, n_review = 0L,
      count_unit = "record", reason = note
    ),
    details = data.frame(
      dataset_row = integer(), source_row = integer(), status = character(),
      reason = character()
    )
  )
}

#' TRUE is a discrepancy, FALSE is a match, NA is unresolved.
#' @noRd
assessed <- function(rows, bad, reason, unit = "record", source_rows = NULL,
                     uncertain = "Insufficient or ambiguous evidence.") {
  if (!length(rows)) {
    return(rule_gap("No applicable comparison."))
  }
  stopifnot(length(rows) == length(bad))
  n <- sum(bad, na.rm = TRUE)
  manual <- sum(is.na(bad))
  status <- if (n) "flag" else if (manual) "review" else "pass"
  detail <- data.frame(
    dataset_row = as.integer(rows),
    source_row = if (is.null(source_rows)) NA_integer_ else
      as.integer(source_rows),
    status = ifelse(is.na(bad), "review", ifelse(bad, "flag", "pass")),
    reason = ifelse(is.na(bad), uncertain, reason)
  )
  list(
    summary = data.frame(
      status = status, n_assessed = length(rows) - manual, n_flagged = n,
      n_review = manual, count_unit = unit,
      reason = switch(status,
        flag = reason[1],
        review = uncertain[1],
        pass = "Matches the confirmed assertion."
      )
    ),
    details = detail[detail$status != "pass", , drop = FALSE]
  )
}

#' @noRd
missing_value <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

#' @noRd
number <- function(x) suppressWarnings(as.numeric(as.character(x)))

#' @noRd
matches_number <- function(x, expected, tolerance) {
  Reduce(`|`, lapply(expected, function(y) {
    is.finite(x) & abs(x - y) <= tolerance
  }))
}

#' @noRd
is_blq <- function(d) {
  if (!"BLQ" %in% names(d)) {
    return(rep(FALSE, nrow(d)))
  }
  toupper(trimws(as.character(d$BLQ))) %in% c("Y", "1", "TRUE")
}

#' @noRd
rule_unit_field <- function(r) {
  if (r$kind %in% c("washout", "change", "baseline", "locf")) {
    "TIME"
  } else {
    r$field
  }
}

#' @noRd
rule_rows <- function(data, where) {
  conditions <- key_pairs(where, condition = TRUE)
  if (!all(names(conditions) %in% names(data))) {
    return(NULL)
  }
  keep <- rep(TRUE, nrow(data))
  for (key in names(conditions)) {
    keep <- keep & as.character(data[[key]]) %in% conditions[[key]]
  }
  which(keep)
}

#' Dictionary keys and storage checks use the entire original table.
#' @noRd
uses_raw_input <- function(r) {
  r$kind %in% c("type", "length", "metadata", "position") ||
    (r$kind == "key" && r$origin == "Local spec")
}

#' @noRd
study_check <- function(r, dataset, study_type, units, source) {
  k <- r$kind
  v <- tokens(r$values)
  field <- r$field
  tol <- r$tolerance
  raw_input <- uses_raw_input(r)
  d <- if (raw_input) dataset$raw else dataset$data
  rows <- rule_rows(d, r$where)
  if (is.null(rows)) {
    return(rule_gap("Filter field unavailable."))
  }
  if (!length(rows)) {
    return(rule_gap("No rows match this rule."))
  }
  if (nzchar(r$unit)) {
    column <- rule_unit_field(r)
    if (!column %in% names(units) || !identical(units[[column]], r$unit)) {
      return(rule_gap(paste("Verify analysis unit for", column), "review"))
    }
  }
  if (k == "study_type") {
    return(assessed(
      NA_integer_, !all(v %in% study_type),
      "Inferred design differs from the confirmed design.", "study"
    ))
  }
  inputs <- c(
    field, names(key_pairs(r$where, condition = TRUE)),
    if (k %in% c(
      "dose", "steady_state", "duration", "interval", "washout", "predose",
      "min_samples", "sample_window", "concentration", "blq", "assay_limit"
    )) "EVID",
    if (k %in% c("min_samples", "concentration")) "MDV",
    if (k == "source_match") names(key_pairs(r$group)) else tokens(r$group)
  )
  inferred <- intersect(inputs, dataset$derived)
  if (length(inferred) && !raw_input) {
    return(rule_gap(paste(inferred[1], "was inferred."), "review"))
  }
  if (k == "source_match") {
    return(check_source(d, rows, source, r))
  }
  group <- tokens(r$group)
  if (!all(group %in% names(d))) {
    return(rule_gap("Missing group or key field."))
  }
  if (k == "key") {
    keys <- d[rows, group, drop = FALSE]
    blank <- Reduce(`|`, lapply(keys, missing_value))
    return(assessed(
      rows, blank | vctrs::vec_duplicate_detect(keys),
      "Missing or duplicated key."
    ))
  }
  if (!field %in% names(d) && k != "duration") {
    if (k == "required") {
      return(assessed(NA_integer_, TRUE, "Required field absent.", "variable"))
    }
    return(rule_gap(paste("Field unavailable:", field)))
  }
  if (raw_input) {
    return(check_metadata(d, rows, r, v))
  }
  if ("ID" %in% group) {
    # A reference dose or measurement can be outside the target filter.
    # Inspect the full stratum before comparing subject records.
    subjects <- intersect(c("STUDYID", "USUBJID"), names(d))
    for (name in setdiff(subjects, group)) {
      known <- !missing_value(d[[name]])
      if (!any(known)) next
      combinations <- unique(d[known, c(group, name), drop = FALSE])
      conflicts <- vctrs::vec_duplicate_detect(combinations[group])
      ambiguous <- combinations[conflicts, group, drop = FALSE]
      if (nrow(ambiguous) && any(vctrs::vec_in(d[rows, group], ambiguous))) {
        return(rule_gap(paste("Verify grouped IDs against", name), "review"))
      }
    }
  }
  if (k %in% c(
    "interval", "predose", "washout", "min_samples",
    "baseline", "locf", "change"
  )) {
    return(check_grouped(d, rows, r, v, group))
  }
  doses <- k %in% c("dose", "steady_state", "duration")
  samples <- k %in% c("sample_window", "concentration", "blq", "assay_limit")
  population <- rows
  if (doses || samples) {
    if (!"EVID" %in% names(d)) {
      return(rule_gap("Missing EVID."))
    }
    events <- if (doses) c(1, 4) else 0
    rows <- rows[d$EVID[rows] %in% events]
  }
  if (k == "blq") {
    if (!"BLQ" %in% names(d)) {
      return(rule_gap("No BLQ flag."))
    }
    rows <- rows[is_blq(d)[rows]]
  }
  if (k == "concentration") {
    if (!"MDV" %in% names(d)) {
      return(rule_gap("Missing MDV."))
    }
    rows <- rows[d$MDV[rows] %in% 0 & !is_blq(d)[rows] & is.finite(d$DV[rows])]
  }
  if (k == "sample_window") {
    if (!"NTIME" %in% names(d)) {
      return(rule_gap("No nominal times."))
    }
    keys <- d[group]
    missing <- Reduce(`|`, lapply(keys, missing_value))
    if (any(missing[population])) {
      return(rule_gap("Missing group identifiers.", "review"))
    }
    ids <- vctrs::vec_group_id(keys)
    w <- number(v)
    i <- rows[which(d$NTIME[rows] == w[1])]
    absent <- setdiff(ids[population], ids[i])
    x <- d[[field]][i]
    bad <- x < w[1] - w[2] - tol | x > w[1] + w[3] + tol
    return(assessed(
      c(i, population[match(absent, ids[population])]),
      c(bad, rep(NA, length(absent))),
      "Outside the confirmed sampling window.",
      uncertain = "Missing actual time or no nominal sample in group."
    ))
  }
  if (!length(rows)) {
    return(rule_gap("No applicable events."))
  }
  if (k == "duration") {
    return(check_duration(d, rows, r))
  }
  x <- d[[field]][rows]
  if (k == "required") {
    return(assessed(rows, missing_value(x), "Missing required value."))
  }
  if (k %in% c("eligibility", "concentration", "period_time")) {
    bounds <- number(v)
    x <- number(x)
    bad <- x < bounds[1] - tol | x > bounds[2] + tol
    return(assessed(rows, bad, "Outside the confirmed range."))
  }
  if (k == "blq" && identical(v, "HALF_LLOQ")) {
    if (!"LLOQ" %in% names(d)) {
      return(rule_gap("Missing LLOQ."))
    }
    limit <- number(d$LLOQ[rows])
    bad <- !is.finite(number(x)) | abs(number(x) - limit / 2) > tol
    bad[!is.finite(limit) | limit <= 0] <- NA
    return(assessed(rows, bad, "Inconsistent half-LLOQ substitution."))
  }
  numeric_match <- tol > 0 && all(is.finite(number(v)))
  if (k %in% c("dose", "assay_limit") || numeric_match) {
    bad <- !matches_number(number(x), number(v), tol)
  } else {
    bad <- !as.character(x) %in% v
    bad[is.na(x)] <- !"NA" %in% v
  }
  assessed(rows, bad, paste("Unexpected value for", field))
}

#' @noRd
check_metadata <- function(d, rows, rule, v) {
  field <- rule$field
  x <- d[[field]]
  if (rule$kind == "length") {
    bad <- nchar(as.character(x[rows])) > number(v)
    return(assessed(rows, bad, "Text exceeds the maximum length."))
  }
  bad <- switch(rule$kind,
    position = match(field, names(d)) != number(v),
    type = !switch(v,
      numeric = if (rule$origin == "Local spec") {
        typeof(x) %in% c("integer", "double") && !is.factor(x)
      } else {
        is.numeric(x)
      },
      character = is.character(x),
      logical = is.logical(x)
    ),
    metadata = {
      actual <- attr(x, v[1], exact = TRUE)
      if (is.null(actual)) {
        return(rule_gap("Metadata unavailable.", "review"))
      }
      !identical(as.character(actual), v[2])
    }
  )
  assessed(NA_integer_, bad, "Variable metadata mismatch.", "variable")
}

#' @noRd
check_duration <- function(d, rows, r) {
  duration <- rep(NA_real_, length(rows))
  rate_based <- duration
  if ("DUR" %in% names(d)) duration <- d$DUR[rows]
  if (all(c("RATE", "AMT") %in% names(d))) {
    rate_based <- ifelse(d$RATE[rows] > 0, d$AMT[rows] / d$RATE[rows], NA_real_)
  }
  wrong <- function(x) {
    is.finite(x) & abs(x - number(r$values)) > r$tolerance
  }
  bad <- wrong(duration) | wrong(rate_based)
  bad[!is.finite(duration) & !is.finite(rate_based)] <- NA
  assessed(rows, bad, "Infusion duration differs from plan.")
}
