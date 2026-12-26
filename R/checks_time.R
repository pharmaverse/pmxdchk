#' CORE-TIME-001: TIME non-decreasing within subject
#'
#' Within each subject (and occasion when present), flags records where TIME
#' decreases relative to the previous record in dataset row order. Reset records
#' (EVID 3 or 4) may restart the clock and are not flagged.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_time_nondecreasing <- function(data, thresholds) {
  time <- data$TIME
  reset <- if ("EVID" %in% names(data)) {
    data$EVID %in% c(3, 4)
  } else {
    rep(FALSE, nrow(data))
  }
  keys <- intersect(c("ID", "OCC", "PERIOD", "DOSNO"), names(data))
  grp <- dplyr::group_indices(dplyr::group_by(
    data, dplyr::across(dplyr::all_of(keys))
  ))
  # Keep reset boundaries even when the reset itself has an invalid TIME.
  ord <- order(grp)
  segment <- cumsum(!duplicated(grp[ord]) | reset[ord])
  usable <- is.finite(time[ord]) & !is.na(data$ID[ord])
  rows <- ord[usable]
  same <- diff(segment[usable]) == 0
  flagged <- sort(rows[which(same & diff(time[rows]) < 0) + 1L])

  if (length(flagged) == 0) {
    return(result_pass("TIME is non-decreasing within each subject."))
  }
  result_flag(
    message = paste0(
      length(flagged), " record(s) where TIME decreases within a subject."
    ),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' CORE-TIME-002: Same-time event pattern review
#'
#' Flags multiple dose records (EVID 1 or 4) that share the same subject, TIME,
#' compartment and occasion when present.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_time_same_time_events <- function(data, thresholds) {
  doses <- which(is_dose(data$EVID) & is.finite(data$TIME) & !is.na(data$ID))
  keys <- intersect(
    c("ID", "TIME", "DRUGID", "CMT", "OCC", "PERIOD", "DOSNO"), names(data)
  )
  key <- data[doses, keys, drop = FALSE]
  flagged <- doses[duplicated(key) | duplicated(key, fromLast = TRUE)]

  if (length(flagged) == 0) {
    return(result_pass("No multiple dose records share a subject-time."))
  }
  result_flag(
    message = paste0(
      length(flagged), " dose record(s) share a subject-time with another dose."
    ),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' CORE-TIME-003: Negative TIME review
#'
#' Summarizes records with a negative TIME. Flags those on dose records and,
#' when VISIT is mapped, those recorded at a different visit than the subject's
#' first dose. Other negative times are predose samples and are kept as they
#' are, reported descriptively.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_time_negative <- function(data, thresholds) {
  time <- data$TIME
  evid <- if ("EVID" %in% names(data)) {
    data$EVID
  } else {
    rep(NA_real_, nrow(data))
  }
  neg <- which(!is.na(time) & time < 0)
  if (length(neg) == 0) {
    return(result_pass("No negative TIME values."))
  }
  is_dose <- is_dose(evid)
  assessment <- ifelse(is_dose[neg], "dose record", "predose (expected)")
  by <- tibble::tibble(assessment = assessment)
  if (all(c("VISIT", "ID") %in% names(data))) {
    visit <- as.character(data$VISIT)
    id <- as.character(data$ID)
    first <- which(is_dose & !duplicated(ifelse(is_dose, id, NA)))
    dose_visit <- visit[first][match(id[neg], id[first])]
    off_visit <- !is_dose[neg] & !is.na(dose_visit) & visit[neg] != dose_visit
    assessment[off_visit] <- "not at the first-dose visit"
    by <- tibble::tibble(assessment = assessment, VISIT = visit[neg])
  }
  summary <- dplyr::count(by, dplyr::across(dplyr::everything()), name = "n")
  flagged <- neg[assessment != "predose (expected)"]
  if (length(flagged) == 0) {
    return(result_pass(
      paste0(
        length(neg), " negative TIME record(s), all predose records before ",
        "the first dose."
      ),
      summary_table = summary
    ))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  records$issue <- assessment[assessment != "predose (expected)"]
  result_flag(
    message = paste0(
      length(flagged), " of ", length(neg),
      " negative TIME record(s) need review: ",
      paste(unique(records$issue), collapse = "; "), "."
    ),
    n_flagged = length(flagged),
    flagged_records = records,
    summary_table = summary
  )
}

#' CORE-TIME-004: Actual vs nominal time descriptive difference
#'
#' When both actual (TIME) and nominal (NTIME) times are present, compares the
#' actual-minus-nominal difference among observations sharing a nominal time
#' (and analyte / compartment) and flags robust (MAD-based) outliers.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `outlier_nmad`.
#' @return A partial check result.
#' @noRd
check_time_actual_nominal <- function(data, thresholds) {
  if (!"NTIME" %in% names(data)) {
    return(result_skip("No nominal time variable present."))
  }
  actual <- data$TIME
  nominal <- data$NTIME
  is_obs <- if ("EVID" %in% names(data)) {
    data$EVID %in% 0
  } else {
    rep(TRUE, nrow(data))
  }
  idx <- which(is_obs & is.finite(actual) & is.finite(nominal))
  if (length(idx) < 3) {
    return(result_skip("Too few records with both actual and nominal time."))
  }

  diff <- actual - nominal
  grp <- paste(obs_group(data), nominal)
  groups <- split(idx, grp[idx])
  groups <- groups[lengths(groups) >= 3]
  if (!length(groups)) {
    return(result_skip("No group with three observations at a nominal time."))
  }
  flagged <- unlist(lapply(groups, function(i) {
    i[robust_outliers(diff[i], thresholds$outlier_nmad)]
  }), use.names = FALSE)
  flagged <- sort(flagged)
  if (length(flagged) == 0) {
    return(result_pass("Actual-nominal time differences are unremarkable."))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  records$time_difference <- diff[flagged]
  result_flag(
    message = paste0(
      length(flagged),
      " observation(s) whose actual-nominal time difference is unusual for ",
      "their nominal time point."
    ),
    n_flagged = length(flagged),
    flagged_records = records
  )
}

#' CORE-TIME-005: Supplied versus reconstructed time after dose
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `tad_tolerance`.
#' @return A partial check result.
#' @noRd
check_time_tad <- function(data, thresholds) {
  observed <- is_obs(data$EVID) & is.finite(data$TAD)
  if (!any(observed)) return(result_skip("No observations with numeric TAD."))
  expected <- since_dose(data)$time
  compare <- which(observed & is.finite(expected))
  if (!length(compare)) {
    return(result_skip("No applicable dose start. Check DRUGID and TIME."))
  }
  delta <- data$TAD - expected
  tolerance <- thresholds$tad_tolerance
  # Subtraction of two large clock times can round an exact boundary upward.
  eps <- 8 * .Machine$double.eps * pmax(1, abs(data$TIME), abs(expected))
  rows <- compare[abs(delta[compare]) > tolerance + eps[compare]]
  context <- paste0(
    " Compared ", length(compare), " of ", sum(observed),
    " observations with numeric TAD; tolerance ", tolerance, " TIME units."
  )
  if (!length(rows)) {
    return(result_pass(paste0("TAD agrees with time since dosing.", context)))
  }
  records <- tibble::as_tibble(data[rows, , drop = FALSE])
  records$expected_tad <- expected[rows]
  records$tad_difference <- delta[rows]
  result_flag(
    paste0(length(rows), " TAD value(s) differ from elapsed time.", context),
    length(rows), flagged_records = records
  )
}

#' Register the time checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_time_checks <- function() {
  register_check(
    id = "CORE-TIME-001",
    fn = check_time_nondecreasing,
    title = "TIME Non-Decreasing Within Subject",
    domain = "time",
    severity = "Critical",
    min_vars = c("ID", "TIME"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-002"),
    rule = paste0(
      "Reads records in dataset row order, without sorting, within each ",
      "subject and available OCC, PERIOD or DOSNO. Flags TIME below the ",
      "previous usable time, allowing resets (EVID 3 or 4)."
    ),
    guidance = paste0(
      "Sort the dataset by ID and TIME. NONMEM stops when time decreases ",
      "within an individual."
    )
  )

  register_check(
    id = "CORE-TIME-002",
    fn = check_time_same_time_events,
    title = "Same-Time Event Pattern Review",
    domain = "time",
    severity = "Medium",
    min_vars = c("ID", "TIME", "EVID"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-002"),
    rule = paste0(
      "Flags two or more dose records (EVID 1 or 4) with the same ID, ",
      "TIME, and, when present, DRUGID, CMT, OCC, PERIOD and DOSNO."
    ),
    guidance = paste0(
      "Check for duplicated dosing or a merge error. Split doses into ",
      "different compartments at the same time are not flagged."
    )
  )

  register_check(
    id = "CORE-TIME-003",
    fn = check_time_negative,
    title = "Negative TIME Review",
    domain = "time",
    severity = "Medium",
    min_vars = "TIME",
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-002"),
    rule = paste0(
      "Negative TIME is kept as it is and summarized. Flags negative TIME ",
      "on a dose record and, when VISIT is mapped, on a record whose visit ",
      "differs from the visit of the subject's first dose. Other negative ",
      "times are predose samples and are not flagged."
    ),
    guidance = paste0(
      "Correct negative dose times. For samples outside the first-dose ",
      "visit, check the reference dose used to derive TIME."
    )
  )

  register_check(
    id = "CORE-TIME-004",
    fn = check_time_actual_nominal,
    title = "Actual vs Nominal Time Descriptive Difference",
    domain = "time",
    severity = "Medium",
    min_vars = "TIME",
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-002"),
    rule = paste0(
      "Among observations with the same nominal time (and analyte or ",
      "compartment), flags records whose actual-minus-nominal difference ",
      "is more than the outlier cutoff (robust |z|) away from the median ",
      "difference for that time point."
    ),
    guidance = paste0(
      "Check the sample date and time in the source. A large deviation ",
      "can indicate a wrong date or a sample assigned to the wrong ",
      "nominal time."
    )
  )

  register_check(
    id = "CORE-TIME-005", fn = check_time_tad,
    title = "Time After Dose Reconciliation",
    domain = "time", severity = "Medium",
    min_vars = c("ID", "TIME", "EVID", "AMT", "TAD"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-002"),
    rule = paste(
      "Compares observation TAD to elapsed TIME from the latest applicable",
      "dose start, including scheduled ADDL doses. Skips unmatched samples.",
      "Flags differences above the absolute tolerance (0.01 by default)."
    ),
    guidance = paste(
      "Confirm TAD and TIME use the same units and the start of dosing.",
      "Check ties, resets, product mapping and nominal or end-based TAD."
    )
  )

  invisible(NULL)
}
