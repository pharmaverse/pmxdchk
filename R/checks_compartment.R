#' CORE-CMP-001: CMT basic consistency
#'
#' When CMT is present and mostly populated, flags records with a missing CMT.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_cmp_cmt <- function(data, thresholds) {
  if (!"CMT" %in% names(data)) {
    return(result_skip("No CMT variable present."))
  }
  missing <- is.na(data$CMT) | trimws(as.character(data$CMT)) == ""
  n <- sum(missing)
  if (n == nrow(data)) {
    return(result_skip("CMT is entirely missing."))
  }
  by_event <- as.data.frame(
    table(CMT = data$CMT, EVID = data$EVID, useNA = "ifany"),
    responseName = "n_records", stringsAsFactors = FALSE
  )
  by_event <- tibble::as_tibble(by_event[by_event$n_records > 0, ])
  if (n == 0) {
    return(result_pass(
      "CMT is populated on all records.",
      summary_table = by_event
    ))
  }
  result_flag(
    message = paste0(
      n, " record(s) with missing CMT while CMT is otherwise populated."
    ),
    n_flagged = n,
    flagged_records = tibble::as_tibble(data[which(missing), , drop = FALSE]),
    summary_table = by_event
  )
}

#' CORE-CMP-002: DVID and analyte internal consistency
#'
#' When DVID and an analyte label are present, flags DVID values that map to
#' more than one analyte label.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_cmp_dvid_analyte <- function(data, thresholds) {
  if (!"DVID" %in% names(data)) {
    return(result_skip("No DVID variable present."))
  }
  analyte_col <- detect_col(names(data), "^PARAM$|PARAMCD|ANALYTE")
  if (is.na(analyte_col)) {
    return(result_skip("No analyte label variable present."))
  }
  d <- data.frame(
    DVID = as.character(data$DVID),
    label = as.character(data[[analyte_col]]),
    stringsAsFactors = FALSE
  )
  d <- d[!is.na(d$DVID) & !is.na(d$label), ]
  labels_per_dvid <- tapply(d$label, d$DVID, function(x) length(unique(x)))
  bad <- names(labels_per_dvid)[labels_per_dvid > 1]

  if (length(bad) == 0) {
    return(result_pass("Each DVID maps to a single analyte label."))
  }
  summary <- dplyr::distinct(d[d$DVID %in% bad, ])
  result_flag(
    message = paste0(
      length(bad), " DVID value(s) mapping to multiple analyte labels."
    ),
    n_flagged = length(bad),
    summary_table = tibble::as_tibble(summary)
  )
}

#' CORE-CMP-003: Concentration magnitude review across DVID
#'
#' Compares median log-concentration across DVID groups and flags when the
#' groups differ by more than `thresholds$analyte_magnitude_fold`, for
#' scientist review.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `analyte_magnitude_fold`.
#' @return A partial check result.
#' @importFrom stats median
#' @noRd
check_cmp_magnitude <- function(data, thresholds) {
  if (!"DVID" %in% names(data)) {
    return(result_skip("No DVID variable present."))
  }
  evid <- data$EVID
  mdv <- data$MDV
  dv <- data$DV
  quant <- is_obs(evid) & mdv %in% 0 & !is.na(dv) & dv > 0 & !is.na(data$DVID)
  if (sum(quant) < 3 || length(unique(data$DVID[quant])) < 2) {
    return(result_skip("Fewer than two DVID groups with quantifiable data."))
  }

  med <- tapply(log(dv[quant]), data$DVID[quant], median)
  summary <- tibble::tibble(
    DVID = names(med), median_log_dv = round(as.numeric(med), 3)
  )
  fold <- thresholds$analyte_magnitude_fold
  if (diff(range(med)) > log(fold)) {
    return(result_flag(
      message = paste0(
        "Concentration magnitude differs more than ", fold,
        "-fold across DVID groups."
      ),
      n_flagged = length(med),
      summary_table = summary
    ))
  }
  result_pass(
    paste0(
      "Concentration magnitudes across DVID groups are within ", fold,
      "-fold."
    ),
    summary_table = summary
  )
}

#' Register the compartment checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_compartment_checks <- function() {
  register_check(
    id = "CORE-CMP-001",
    fn = check_cmp_cmt,
    title = "CMT Basic Consistency",
    domain = "compartment",
    severity = "Medium",
    profile = FALSE,
    min_vars = "EVID",
    rule = paste0(
      "When CMT is populated on some records, flags records where it is ",
      "missing. The summary shows CMT by event type."
    ),
    guidance = paste0(
      "Populate CMT on every record; NONMEM otherwise applies the default ",
      "compartment."
    )
  )

  register_check(
    id = "CORE-CMP-002",
    fn = check_cmp_dvid_analyte,
    title = "DVID and Analyte Internal Consistency",
    domain = "compartment",
    severity = "High",
    profile = FALSE,
    unit = "DVID",
    min_vars = "DVID",
    requires = "CORE-OBS-001",
    rule = paste0(
      "Each DVID must map to exactly one analyte label (PARAM, PARAMCD, ",
      "or ANALYTE)."
    ),
    guidance = paste0(
      "Correct the DVID coding so that one identifier never mixes ",
      "analytes."
    )
  )

  register_check(
    id = "CORE-CMP-003",
    fn = check_cmp_magnitude,
    title = "Concentration Magnitude Review Across DVID",
    domain = "compartment",
    severity = "Medium",
    profile = FALSE,
    unit = "DVID group",
    min_vars = c("DVID", "DV", "MDV"),
    requires = c("CORE-CMP-002", "CORE-OBS-005"),
    rule = paste0(
      "Compares the median concentration between DVID groups and flags a ",
      "difference of more than the analyte magnitude ratio set in ",
      "Settings (default 1000-fold)."
    ),
    guidance = paste0(
      "Large differences can be real (parent versus metabolite) or a unit ",
      "mismatch between analytes. Confirm the units."
    )
  )

  invisible(NULL)
}
