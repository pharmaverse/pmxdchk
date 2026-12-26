#' Steady-state constant input under PREDPP
#'
#' @param data A mapped NMPK dataset.
#' @return One logical value per record.
#' @noRd
constant_input <- function(data) {
  if (!all(c("SS", "AMT") %in% names(data))) {
    return(rep(FALSE, nrow(data)))
  }
  rate <- data[["RATE"]] %||% 0
  ii <- data[["II"]] %||% 0
  addl <- data[["ADDL"]] %||% 0
  is_dose(data$EVID) & data$SS %in% 1:3 & data$AMT %in% 0 &
    (is.na(ii) | ii == 0) & (is.na(addl) | addl == 0) &
    (is.na(rate) | rate == -1 | (is.finite(rate) & rate >= 0))
}

#' CORE-DOSE-001: Dose AMT validity
#'
#' A steady-state constant input can have zero AMT.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_amt_validity <- function(data, thresholds) {
  evid <- data$EVID
  amt <- data$AMT

  bad_dose <- is_dose(evid) & (!is.finite(amt) | amt <= 0) &
    !constant_input(data)
  bad_obs <- is_obs(evid) & !is.na(amt) & amt != 0
  flagged <- which(bad_dose | bad_obs)

  if (length(flagged) == 0) {
    return(result_pass("Dose AMT values are valid."))
  }
  result_flag(
    message = paste0(
      length(flagged), " record(s) with suspicious AMT ",
      "(invalid dose amount or non-zero on an observation)."
    ),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' CORE-DOSE-002: Dose amount distribution
#'
#' Lists the distinct dose amounts and flags dose records whose log AMT is a
#' robust (MAD-based) outlier, catching likely unit or pooling errors. The
#' spread is floored at a 1.5-fold difference so that ordinary dose levels in a
#' dataset dominated by one dose are not flagged. The first dose record of each
#' subject is compared with the other first doses and later doses with later
#' doses, unless either set has fewer than three records, so that a loading
#' dose is not an outlier among maintenance doses.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `outlier_nmad`.
#' @return A partial check result.
#' @importFrom stats mad median
#' @noRd
check_dose_distribution <- function(data, thresholds) {
  evid <- data$EVID
  amt <- data$AMT
  dose <- which(is_dose(evid) & !is.na(amt) & amt > 0)
  if (length(dose) < 3) {
    return(result_skip("Too few dose records for distribution review."))
  }

  log_amt <- log(amt[dose])
  first <- !duplicated(data[["ID"]][dose])
  if (length(first) == 0 || min(sum(first), sum(!first)) < 3) {
    first <- rep(TRUE, length(dose))
  }
  z <- stats::ave(log_amt, first, FUN = function(x) {
    abs(x - median(x)) / max(mad(x), log(1.5))
  })
  flagged <- dose[z > thresholds$outlier_nmad]
  n_doses <- table(amt[dose])
  levels <- tibble::tibble(
    AMT = as.numeric(names(n_doses)), n_doses = as.integer(n_doses)
  )
  levels$flagged <- levels$AMT %in% amt[flagged]

  if (length(flagged) == 0) {
    return(result_pass(
      paste0("No dose amount outliers among ", nrow(levels), " dose level(s)."),
      summary_table = levels
    ))
  }
  result_flag(
    message = paste0(
      length(flagged), " dose record(s) with an outlying amount (",
      paste(sort(unique(amt[flagged])), collapse = ", "), ")."
    ),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE]),
    summary_table = levels
  )
}

#' Find subjects with one event type but not another in the same study
#'
#' @param data A mapped NMPK dataset.
#' @param present,required Logical vectors selecting the events to compare.
#' @return A tibble of unique subject keys.
#' @noRd
unmatched_subjects <- function(data, present, required) {
  subjects <- tibble::as_tibble(subject_keys(data))
  dplyr::setdiff(subjects[present, ], subjects[required, ])
}

#' CORE-DOSE-003: Subjects with observations but no dose
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_obs_no_dose <- function(data, thresholds) {
  evid <- data$EVID
  bad <- unmatched_subjects(data, is_obs(evid), is_dose(evid))

  if (!nrow(bad)) {
    return(result_pass("All subjects with observations have dose records."))
  }
  result_flag(
    message = paste0(nrow(bad), " subject(s) with observations but no dose."),
    n_flagged = nrow(bad),
    subject_list = bad
  )
}

#' CORE-DOSE-004: Subjects with dose but no quantifiable observation
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_dose_no_obs <- function(data, thresholds) {
  bad <- unmatched_subjects(data, is_dose(data$EVID), is_quantifiable(data))

  if (!nrow(bad)) {
    return(result_pass("All dosed subjects have a quantifiable observation."))
  }
  result_flag(
    message = paste0(
      nrow(bad), " subject(s) with dose but no quantifiable observation."
    ),
    n_flagged = nrow(bad),
    subject_list = bad
  )
}

#' CORE-DOSE-005: ADDL and II basic validity
#'
#' When ADDL is present, flags negative or non-integer ADDL, positive ADDL on a
#' non-dose record, and (where ADDL is positive) a missing or non-positive II.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_addl_ii <- function(data, thresholds) {
  if (!"ADDL" %in% names(data)) {
    return(result_skip("No ADDL variable present."))
  }
  addl <- data$ADDL
  ii <- if ("II" %in% names(data)) {
    data$II
  } else {
    rep(NA_real_, nrow(data))
  }
  evid <- data$EVID
  have <- !is.na(addl)
  bad_addl <- have & (addl < 0 | addl != round(addl))
  bad_nondose <- have & addl > 0 & !(is_dose(evid))
  bad_ii <- have & addl > 0 & (is.na(ii) | ii <= 0)
  flagged <- which(bad_addl | bad_nondose | bad_ii)

  if (length(flagged) == 0) {
    return(result_pass("ADDL and II values are valid."))
  }
  result_flag(
    message = paste0(length(flagged), " record(s) with invalid ADDL/II."),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' CORE-DOSE-006: Infusion RATE and DUR basic validity
#'
#' When RATE or DUR are present, flags negative RATE other than the NONMEM
#' control values (-1: rate modeled, -2: duration modeled), non-zero RATE on a
#' non-dose record, missing DUR on a RATE = -2 record when the dataset carries a
#' DUR column, and AMT / RATE that disagrees with DUR by more than 5%.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_rate_dur <- function(data, thresholds) {
  if (!"RATE" %in% names(data) && !"DUR" %in% names(data)) {
    return(result_skip("No RATE/DUR variable present."))
  }
  evid <- data$EVID
  rate <- if ("RATE" %in% names(data)) {
    data$RATE
  } else {
    rep(NA_real_, nrow(data))
  }
  dur <- if ("DUR" %in% names(data)) {
    data$DUR
  } else {
    rep(NA_real_, nrow(data))
  }
  amt <- data$AMT
  is_dose <- is_dose(evid)
  issue <- rep(NA_character_, nrow(data))
  issue[
    is_dose & "DUR" %in% names(data) & rate %in% -2 & is.na(dur)
  ] <- "RATE = -2 without DUR"
  mismatch <- is_dose & rate > 0 & dur > 0 &
    abs(amt / rate - dur) > thresholds$rate_dur_tolerance * dur
  issue[which(mismatch)] <- "AMT / RATE differs from DUR"
  issue[!is_dose & !is.na(rate) & rate != 0] <- "RATE on a non-dose record"
  issue[
    !is.na(rate) & rate < 0 & !(rate %in% c(-1, -2))
  ] <- "negative RATE other than -1 or -2"
  flagged <- which(!is.na(issue))

  if (length(flagged) == 0) {
    return(result_pass("Infusion RATE/DUR values are valid."))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  records$issue <- issue[flagged]
  result_flag(
    message = paste0(
      length(flagged), " record(s) with invalid RATE/DUR: ",
      paste(unique(issue[flagged]), collapse = "; "), "."
    ),
    n_flagged = length(flagged),
    flagged_records = records
  )
}

#' CORE-DOSE-007: SS flag basic validity
#'
#' Checks the steady-state event and interval. Whether the model supports
#' superposition (SS = 2) or initialization from prior amounts (SS = 3)
#' requires the control stream.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_ss <- function(data, thresholds) {
  if (!"SS" %in% names(data)) {
    return(result_skip("No SS variable present."))
  }
  ss <- data$SS
  ii <- data[["II"]] %||% 0
  amt <- data[["AMT"]] %||% NA_real_
  repeated <- is_dose(data$EVID) & is.finite(ii) & ii > 0 &
    (is.na(amt) | amt > 0)
  flagged <- which(
    (!is.na(ss) & !ss %in% 0:3) |
      (ss %in% 1:3 & !repeated & !constant_input(data))
  )

  if (length(flagged) == 0) {
    return(result_pass("SS flag values are valid."))
  }
  result_flag(
    message = paste0(length(flagged), " record(s) with invalid SS pattern."),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' CORE-DOSE-008: Matched recorded and reference dose amounts
#'
#' @param data A mapped NMPK dataset with an explicit reference amount.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_dose_reference <- function(data, thresholds) {
  compare <- which(
    is_dose(data$EVID) & is.finite(data$AMT) & is.finite(data$PLANAMT) &
      data$AMT > 0 & data$PLANAMT > 0
  )
  if (!length(compare)) {
    return(result_skip("No dose with positive, paired AMT and PLANAMT."))
  }
  ratio <- data$AMT[compare] / data$PLANAMT[compare]
  bad <- which(abs(ratio - 1) > sqrt(.Machine$double.eps))
  if (!length(bad)) {
    return(result_pass(paste(length(compare), "doses agree with PLANAMT.")))
  }
  records <- tibble::as_tibble(data[compare[bad], , drop = FALSE])
  records$amount_ratio <- ratio[bad]
  result_flag(
    paste(length(bad), "of", length(compare), "doses differ from PLANAMT."),
    length(bad), flagged_records = records
  )
}

#' Register the dosing checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_dosing_checks <- function() {
  register_check(
    id = "CORE-DOSE-001",
    fn = check_dose_amt_validity,
    title = "Dose AMT Validity",
    domain = "dosing",
    severity = "Critical",
    min_vars = c("EVID", "AMT"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Flags dose records (EVID 1 or 4) with missing, zero, or negative ",
      "AMT, except for zero AMT on steady-state constant input. Flags ",
      "observation records (EVID 0) with a non-zero AMT."
    ),
    guidance = paste0(
      "Verify the administered dose, event type and steady-state regimen."
    )
  )

  register_check(
    id = "CORE-DOSE-002",
    fn = check_dose_distribution,
    title = "Dose Amount Distribution",
    domain = "dosing",
    severity = "High",
    min_vars = c("EVID", "AMT"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Lists the distinct dose amounts. Flags amounts whose log value is ",
      "more than the outlier cutoff (robust |z|) from the median, with a ",
      "minimum spread equal to a 1.5-fold difference so that ordinary ",
      "dose levels are not flagged. A subject's first dose is compared ",
      "with the first doses of the other subjects and later doses with ",
      "later doses, so that a loading dose is not flagged."
    ),
    guidance = paste0(
      "Check flagged amounts for unit errors (mg versus ug) or data entry ",
      "errors against the exposure source data."
    )
  )

  register_check(
    id = "CORE-DOSE-003",
    fn = check_dose_obs_no_dose,
    title = "Subjects with Observations but No Dose",
    domain = "dosing",
    severity = "Critical",
    unit = "subject",
    min_vars = c("ID", "EVID"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Flags subjects with at least one observation record (EVID 0) and ",
      "no dose record (EVID 1 or 4) in the same study."
    ),
    guidance = paste0(
      "Check whether dosing records were lost in a merge or the subject ",
      "was never dosed (for example placebo). Add the doses or exclude ",
      "the subject."
    )
  )

  register_check(
    id = "CORE-DOSE-004",
    fn = check_dose_dose_no_obs,
    title = "Subjects with Dose but No Quantifiable Observation",
    domain = "dosing",
    severity = "Medium",
    unit = "subject",
    min_vars = c("ID", "EVID", "MDV", "DV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "Flags subjects with a dose record and no observation having MDV = ",
      "0 and a finite DV without a BLQ or censoring flag in the same study."
    ),
    guidance = paste0(
      "Confirm missing or censored samples against the source. Censored ",
      "observations can still contribute to a likelihood-based analysis."
    )
  )

  register_check(
    id = "CORE-DOSE-005",
    fn = check_dose_addl_ii,
    title = "ADDL and II Basic Validity",
    domain = "dosing",
    severity = "High",
    min_vars = "EVID",
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Flags negative or non-integer ADDL, ADDL above zero on a non-dose ",
      "record, and ADDL above zero with a missing or non-positive II."
    ),
    guidance = paste0(
      "ADDL needs a positive dosing interval II on the same dose record. ",
      "Correct the pair."
    )
  )

  register_check(
    id = "CORE-DOSE-006",
    fn = check_dose_rate_dur,
    title = "Infusion RATE and DUR Basic Validity",
    domain = "dosing",
    severity = "Critical",
    min_vars = c("EVID", "AMT"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Flags negative RATE other than -1 (rate estimated) and -2 ",
      "(duration estimated), a non-zero RATE on a non-dose record, a ",
      "missing DUR on a RATE = -2 record when the dataset has a DUR ",
      "column, and AMT / RATE differing from DUR by more than the ",
      "tolerance set in the thresholds (default 5%). ",
      "Placeholders such as -99 are not valid NONMEM values."
    ),
    guidance = paste0(
      "Replace placeholder values and reconcile AMT, RATE, and DUR ",
      "against the infusion records."
    )
  )

  register_check(
    id = "CORE-DOSE-007",
    fn = check_dose_ss,
    title = "SS Flag Basic Validity",
    domain = "dosing",
    severity = "High",
    min_vars = "EVID",
    requires = "CORE-STRUCT-003",
    rule = paste0(
      "Flags SS outside 0, 1, 2, 3 and non-zero SS outside dose events. ",
      "Repeated steady-state doses need positive II. Constant input ",
      "uses zero AMT, II and ADDL with RATE zero, positive or -1. ",
      "Unused II, ADDL and RATE default to zero."
    ),
    guidance = paste0(
      "Check SS and the dosing interval. Confirm model support for ",
      "superposition (SS = 2) or prior amounts as initial estimates ",
      "(SS = 3) in the control stream."
    )
  )

  register_check(
    id = "CORE-DOSE-008", fn = check_dose_reference,
    title = "Recorded vs Reference Dose",
    domain = "dosing", severity = "Medium",
    min_vars = c("EVID", "AMT", "PLANAMT"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-002"),
    rule = paste(
      "Compares positive AMT and PLANAMT in the same units on dose rows.",
      "A dose group or category is not a reference amount."
    ),
    guidance = paste(
      "Confirm the reference and units. Review titration, rounding, split",
      "doses, weight-based adjustments and documented reductions before",
      "querying a discrepancy."
    )
  )

  invisible(NULL)
}
