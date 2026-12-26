#' CORE-OBS-001: MDV and DV consistency
#'
#' Flags records where MDV and DV disagree: MDV = 0 (not missing) but DV is
#' missing, an observation (EVID 0) marked MDV = 1 yet carrying a non-zero DV,
#' and dose records (EVID 1 or 4) that carry a non-zero DV or MDV = 0.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_obs_mdv_dv <- function(data, thresholds) {
  evid <- data$EVID
  mdv <- data$MDV
  dv <- data$DV
  is_dose <- is_dose(evid)
  has_dv <- !is.na(dv) & dv != 0

  issue <- rep(NA_character_, nrow(data))
  issue[which(mdv == 1 & is_obs(evid) & has_dv)] <- "MDV = 1 with a DV value"
  issue[which(evid %in% c(2, 3) & mdv %in% c(0, 100))] <-
    "non-observation event with observed MDV"
  issue[which(is_dose & mdv %in% c(0, 100))] <- "dose record with observed MDV"
  issue[which(is_dose & has_dv)] <- "dose record with a DV value"
  issue[which(mdv == 0 & is.na(dv))] <- "MDV = 0 with missing DV"
  issue[which(mdv == 100 & is.na(dv))] <- "MDV = 100 with missing DV"
  issue[!is.na(mdv) & !mdv %in% c(0, 1, 100, 101)] <- "invalid MDV code"
  flagged <- which(!is.na(issue))

  if (length(flagged) == 0) {
    return(result_pass("MDV and DV are consistent."))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  records$issue <- issue[flagged]
  result_flag(
    message = paste0(
      length(flagged), " record(s) with inconsistent MDV/DV: ",
      paste(unique(issue[flagged]), collapse = "; "), "."
    ),
    n_flagged = length(flagged),
    flagged_records = records
  )
}

#' CORE-OBS-004: Predose concentration descriptive review
#'
#' Flags quantifiable observations before the first dose in a time sequence
#' whose concentration exceeds `thresholds$predose_cmax_frac` of the
#' highest post-dose concentration for that subject and analyte / compartment.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `predose_cmax_frac`.
#' @return A partial check result.
#' @noRd
check_obs_predose <- function(data, thresholds) {
  time <- data$TIME
  evid <- data$EVID
  dv <- data$DV
  history <- dose_histories(data)
  period <- history$period
  doses <- which(is_dose(evid) & is.finite(time) & !is.na(data$ID))
  if (!length(doses)) {
    return(result_skip("No timed dose available for a predose comparison."))
  }
  doses <- doses[order(time[doses])]
  first <- doses[match(period, period[doses])]
  positive <- is_quantifiable(data) & dv > 0 & is.finite(time)
  quant <- which(positive & !is.na(first))
  if (!length(quant) && any(positive & history$unresolved)) {
    return(result_skip("No matched predose product. Confirm DRUGID."))
  }
  at <- time[first[quant]]
  before <- time[quant] < at | (time[quant] == at & quant < first[quant])
  predose <- quant[before]
  if (length(predose) == 0) {
    return(result_pass("No quantifiable predose concentrations."))
  }

  key <- paste(period, obs_group(data))
  post <- setdiff(quant, predose)
  cmax <- tapply(dv[post], key[post], max)[key[predose]]
  ratio <- dv[predose] / as.numeric(cmax)
  if (!any(is.finite(ratio))) {
    return(result_skip("No post-dose Cmax for the predose samples."))
  }
  hit <- which(ratio > thresholds$predose_cmax_frac)
  if (length(hit) == 0) {
    return(result_pass(paste0(
      "No predose concentration above ",
      100 * thresholds$predose_cmax_frac, "% of the subject's Cmax."
    )))
  }
  records <- tibble::as_tibble(data[predose[hit], , drop = FALSE])
  records$pct_of_cmax <- round(100 * ratio[hit], 1)
  result_flag(
    message = paste0(
      length(hit), " predose record(s) above ",
      100 * thresholds$predose_cmax_frac, "% of the subject's Cmax."
    ),
    n_flagged = length(hit),
    flagged_records = records
  )
}

#' CORE-OBS-005: Concentration outlier detection
#'
#' Flags quantifiable observations whose log-concentration is a robust
#' (MAD-based) outlier among observations of the same analyte / compartment and
#' nominal time (or similar elapsed time without nominal time),
#' using `thresholds$outlier_nmad`. Concentrations are divided by the subject's
#' reference dose (see `since_dose()`) so that dose levels are comparable;
#' observations without one are then left out. Groups with fewer than
#' `thresholds$outlier_min_n`
#' observations are not assessed.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `outlier_nmad` and `review_nmad`.
#' @param review Restrict flags to the optional lower review band.
#' @return A partial check result.
#' @noRd
check_obs_outliers <- function(data, thresholds, review = FALSE) {
  high <- thresholds$outlier_nmad
  lower <- thresholds$review_nmad
  if (review && (lower <= 0 || lower >= high)) {
    return(result_skip("Use a positive review cutoff below the main cutoff."))
  }
  dv <- data$DV
  obs <- which(is_quantifiable(data) & dv > 0)
  positive <- length(obs)
  since <- since_dose(data)
  unresolved <- sum(since$unresolved[obs])
  obs <- obs[!since$unresolved[obs]]
  note <- if (unresolved) {
    paste0(" ", unresolved, " unmatched product reference(s); confirm DRUGID.")
  } else {
    ""
  }
  if (unresolved && !length(obs)) return(result_skip(trimws(note)))
  dose <- since$amount
  by_dose <- any(!is.na(dose[obs]))
  shared <- sum(since$clock_only[obs])
  if (shared) {
    note <- paste0(
      note, " ", shared, " with no unique dose amount; ",
      if (by_dose) "not assessed." else "using unnormalized DV."
    )
  }
  if (by_dose) {
    dv <- dv / dose
    obs <- obs[!is.na(dv[obs])]
  }

  by_time <- any(is.finite(data[["NTIME"]][obs]))
  by_tad <- !by_time && any(!is.na(since$time[obs]))
  grp <- obs_group(data)
  if (by_time) {
    obs <- obs[is.finite(data$NTIME[obs])]
    grp <- paste(grp, data$NTIME)
  } else {
    elapsed <- if (by_tad) since$time else data[["TIME"]]
    if (!any(is.finite(elapsed[obs]))) {
      return(result_skip(paste0("No timed quantifiable observations.", note)))
    }
    band <- rep(-Inf, nrow(data))
    after <- which(is.finite(elapsed) & elapsed > 0)
    band[after] <- round(log2(elapsed[after]))
    obs <- obs[is.finite(data$TIME[obs])]
    grp <- paste(grp, if (by_tad) since$first, band)
  }
  groups <- split(obs, grp[obs])
  groups <- groups[lengths(groups) >= thresholds$outlier_min_n]
  assessed <- sum(lengths(groups))
  coverage <- paste0(
    " Assessed ", assessed, "/", positive, " positive observations; ",
    length(obs) - assessed, " in small groups.", note
  )
  if (length(groups) == 0) {
    return(result_skip(paste0(
      "Too few quantifiable observations for outlier detection.", coverage
    )))
  }
  flagged <- sort(unlist(lapply(groups, function(i) {
    values <- log(dv[i])
    primary <- robust_outliers(values, high)
    if (review) {
      i[robust_outliers(values, lower) & !primary]
    } else {
      i[primary]
    }
  }), use.names = FALSE))

  scope <- paste0(
    if (by_dose) "dose-normalized ",
    "concentration outlier(s) relative to ",
    if (by_time) {
      "their nominal time point"
    } else if (by_tad) {
      "observations at a similar time after dose"
    } else {
      "observations at a similar time"
    }
  )
  if (length(flagged) == 0) {
    return(result_pass(paste0(
      "No ", if (review) "additional ", scope, ".", coverage
    )))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  matched <- grp[flagged]
  records$group_records <- unname(lengths(groups)[matched])
  if ("ID" %in% names(data)) {
    keys <- subject_keys(data)
    counts <- vapply(groups[unique(matched)], function(i) {
      i <- i[!is.na(data$ID[i])]
      nrow(unique(keys[i, , drop = FALSE]))
    }, integer(1))
    records$group_subjects <- unname(counts[matched])
  }
  if (by_dose) {
    records$reference_amount <- dose[flagged]
    records$dose_normalized_dv <- dv[flagged]
  }
  result_flag(
    message = paste0(
      length(flagged), " ", scope,
      if (review) paste0(" (", lower, " < robust |z| <= ", high, ").")
      else paste0(" (robust |z| > ", high, ")."),
      coverage
    ),
    n_flagged = length(flagged),
    flagged_records = records,
    subject_list = tibble::tibble(ID = unique(data$ID[flagged]))
  )
}

#' CORE-OBS-007: Optional concentration review below the high cutoff
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds The shared comparison thresholds.
#' @return A partial check result.
#' @noRd
check_obs_review <- function(data, thresholds) {
  check_obs_outliers(data, thresholds, review = TRUE)
}

#' CORE-OBS-002: BLQ/CENS/LLOQ internal consistency
#'
#' When a BLQ or censoring flag and an LLOQ variable are present, flags records
#' marked below the limit of quantification whose DV is above the LLOQ, and
#' unmarked observations with MDV = 0 whose DV is below it.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_obs_blq_consistency <- function(data, thresholds) {
  flag_col <- role_col(data, "BLQ")
  if (is.na(flag_col)) {
    return(result_skip(
      "No BLQ or censoring flag mapped; covered by MDV/DV checks."
    ))
  }
  is_blq <- is_positive_flag(data[[flag_col]])
  lloq_col <- role_col(data, "LLOQ")
  if (is.na(lloq_col)) {
    return(result_skip(
      paste0(sum(is_blq), " BLQ record(s); no LLOQ variable to cross-check.")
    ))
  }
  dv <- data$DV
  lloq <- to_number(data[[lloq_col]])
  usable <- is_obs(data$EVID) & is.finite(dv) & is.finite(lloq) &
    (is_blq | data$MDV %in% 0)
  if (!any(usable)) {
    return(result_skip("No observations with comparable DV and LLOQ values."))
  }

  issue <- rep(NA_character_, nrow(data))
  issue[usable & is_blq & dv > lloq] <- "marked BLQ but DV above LLOQ"
  issue[
    usable & !is_blq & dv < lloq
  ] <- "DV below LLOQ but not marked BLQ"
  flagged <- which(!is.na(issue))
  if (length(flagged) == 0) {
    return(result_pass("BLQ records are consistent with the reported LLOQ."))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  records$issue <- issue[flagged]
  result_flag(
    message = paste0(
      length(flagged), " record(s) where ", flag_col, ", DV, and ", lloq_col,
      " disagree."
    ),
    n_flagged = length(flagged),
    flagged_records = records
  )
}

#' CORE-OBS-003: BLQ in the middle of a profile
#'
#' Flags BLQ/censored observations that have quantifiable observations both
#' before and after them within the same subject, analyte / compartment, and
#' dosing interval. A BLQ trough followed by the next dose is therefore not
#' flagged.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_obs_blq_middle <- function(data, thresholds) {
  flag_col <- role_col(data, "BLQ")
  if (is.na(flag_col)) {
    return(result_skip("No BLQ or censoring flag mapped."))
  }
  time <- data$TIME
  is_blq <- is_positive_flag(data[[flag_col]])
  quantified <- is_quantifiable(data)
  obs <- which(is_obs(data$EVID) & is.finite(time) & !is.na(data$ID))
  if (!any(is_blq[obs])) {
    return(result_pass("No BLQ observations to review."))
  }
  key <- paste(since_dose(data)$interval, obs_group(data))
  flagged <- unlist(lapply(split(obs, key[obs]), function(rows) {
    measured <- time[rows[quantified[rows]]]
    if (length(measured) < 2) return(integer())
    rows[is_blq[rows] & time[rows] > min(measured) & time[rows] < max(measured)]
  }), use.names = FALSE)
  if (length(flagged) == 0) {
    return(result_pass("No BLQ records surrounded by quantifiable records."))
  }
  result_flag(
    message = paste0(
      length(flagged),
      " BLQ record(s) between quantifiable records in a dosing interval."
    ),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[sort(flagged), , drop = FALSE])
  )
}

#' CORE-OBS-006: Minimum quantifiable PK records per subject or occasion
#'
#' Flags subjects (or subject-occasions) with fewer than
#' `thresholds$min_quantifiable_n` quantifiable observations, unless they are
#' enough to be the design of the study, see `by_design()`.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `min_quantifiable_n`.
#' @return A partial check result.
#' @noRd
check_obs_min_records <- function(data, thresholds) {
  quant <- is_quantifiable(data)
  keys <- subject_keys(data)
  for (name in intersect(c("OCC", "PERIOD"), names(data))) {
    keys[[name]] <- data[[name]]
  }
  groups <- dplyr::group_by(keys, dplyr::across(dplyr::everything()))
  counts <- dplyr::group_keys(groups)
  counts$n_quantifiable <- tabulate(
    dplyr::group_indices(groups)[quant], nbins = nrow(counts)
  )
  n <- thresholds$min_quantifiable_n
  bad <- counts[counts$n_quantifiable < n, ]
  if (nrow(bad) == 0) {
    return(result_pass(paste0(
      "All subjects/occasions have at least ", n, " quantifiable records."
    )))
  }
  if (by_design(nrow(bad), nrow(counts))) {
    return(result_pass(paste0(
      nrow(bad), " of ", nrow(counts), " subject/occasion(s) have fewer than ",
      n, " quantifiable records: sparse sampling, taken as the design of ",
      "the study."
    )))
  }
  result_flag(
    message = paste0(
      nrow(bad), " subject/occasion(s) with fewer than ", n,
      " quantifiable records."
    ),
    n_flagged = nrow(bad),
    subject_list = tibble::as_tibble(bad)
  )
}

#' Register the observations checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_observations_checks <- function() {
  register_check(
    id = "CORE-OBS-001",
    fn = check_obs_mdv_dv,
    title = "MDV and DV Consistency",
    domain = "observations",
    severity = "Critical",
    min_vars = c("EVID", "MDV", "DV"),
    requires = "CORE-STRUCT-001",
    rule = paste0(
      "Checks MDV codes 0, 1, 100 and 101. Flags MDV 0 or 100 with ",
      "missing DV or on events 1 to 4. Also flags non-zero DV on a dose ",
      "or on an observation marked MDV 1."
    ),
    guidance = paste0(
      "Check whether the observation is meant to contribute. MDV 100 and ",
      "101 are special versions of 0 and 1 that normally omit a record ",
      "during estimation and covariance steps."
    )
  )

  register_check(
    id = "CORE-OBS-005",
    fn = check_obs_outliers,
    title = "Concentration Outlier Detection",
    domain = "observations",
    severity = "High",
    min_vars = c("EVID", "MDV", "DV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "Among quantifiable observations with the same nominal time and ",
      "analyte or compartment, flags log concentrations more than the ",
      "outlier cutoff (robust |z|) from the group median. When no nominal ",
      "time is mapped, observations are grouped by the time since the ",
      "subject's latest dose instead, in bands that each span a twofold ",
      "range, separately after a first dose and after later doses; ",
      "without a usable dose record, by TIME in the same bands. ",
      "Groups smaller than the minimum group size are not ",
      "assessed. Concentrations are first ",
      "divided by the amount of the subject's most recent applicable dose ",
      "(DRUGID or matched dosing and observation compartments). ",
      "Records without a unique dose amount are left out of normalized ",
      "groups. If no amount is usable, compare unnormalized DV only ",
      "where product timing is not ambiguous."
    ),
    guidance = paste0(
      "Open the subject in Profiles. Check units, sample swaps, and ",
      "dosing history before excluding anything; an outlier is a prompt ",
      "for review, not proof of error. When every observation of a ",
      "subject is flagged, check the dose amount first (CORE-DOSE-002): ",
      "concentrations are compared per unit of dose."
    )
  )

  register_check(
    id = "CORE-OBS-007", fn = check_obs_review,
    title = "Additional Concentration Review", domain = "observations",
    severity = "Medium", min_vars = c("EVID", "MDV", "DV"),
    requires = "CORE-OBS-005",
    rule = paste(
      "Optional. Flags only concentrations above a lower robust cutoff",
      "and at or below the primary cutoff. Uses the same coverage and",
      "product-specific comparisons as CORE-OBS-005. Zero disables this band."
    ),
    guidance = paste(
      "Review the comparison group size, distinct subjects, units and",
      "sample timing. These are secondary signals, not confirmed errors."
    )
  )

  register_check(
    id = "CORE-OBS-004",
    fn = check_obs_predose,
    title = "Predose Concentration Descriptive Review",
    domain = "observations",
    severity = "Medium",
    min_vars = c("ID", "TIME", "EVID", "MDV", "DV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "Flags a quantifiable observation before the first dose exceeding ",
      "the cutoff (default 5%) of the post-dose Cmax for that subject, ",
      "analyte and clock sequence. At equal TIME, row order determines ",
      "whether a sample precedes the dose."
    ),
    guidance = paste0(
      "Check for carryover from a previous period, a wrong sample time, ",
      "or a sample swap. Confirm the appropriate cutoff for the design."
    )
  )

  register_check(
    id = "CORE-OBS-002",
    fn = check_obs_blq_consistency,
    title = "BLQ/CENS/LLOQ Internal Consistency",
    domain = "observations",
    severity = "Critical",
    min_vars = c("EVID", "DV", "MDV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "The variable mapped to BLQ marks a record as below the limit of ",
      "quantification; it can be a BLQ flag or CENS, the censoring ",
      "indicator used by likelihood-based BLQ methods such as M3. Compares ",
      "observations with finite DV and LLOQ only. Flags marked observations ",
      "above LLOQ and unmarked observations with MDV = 0 below LLOQ."
    ),
    guidance = paste0(
      "Correct the BLQ flag, DV, or LLOQ so they agree with the ",
      "bioanalytical report."
    )
  )

  register_check(
    id = "CORE-OBS-003",
    fn = check_obs_blq_middle,
    title = "BLQ in Middle of Profile",
    domain = "observations",
    severity = "Medium",
    min_vars = c("ID", "TIME", "EVID", "MDV", "DV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "Flags a BLQ observation that has a quantifiable observation both ",
      "before and after it within the same subject, analyte, and dosing ",
      "interval. Trough samples before the next dose are not flagged."
    ),
    guidance = paste0(
      "Review the profile. An isolated BLQ between quantifiable samples ",
      "may be a sample swap or assay issue; decide how to handle it and ",
      "document the decision."
    )
  )

  register_check(
    id = "CORE-OBS-006",
    fn = check_obs_min_records,
    title = "Minimum Quantifiable PK Records Per Subject or Occasion",
    domain = "observations",
    severity = "Medium",
    unit = "subject",
    min_vars = c("ID", "EVID", "MDV", "DV"),
    requires = "CORE-OBS-001",
    rule = paste0(
      "Within each study, flags subjects or OCC/PERIOD groups with fewer ",
      "quantifiable observations (MDV = 0, finite DV, no BLQ flag) than the ",
      "minimum set in the thresholds. When more than one in ten has that ",
      "few (and at least three), the sampling is sparse by design and ",
      "nothing is flagged."
    ),
    guidance = paste0(
      "Decide whether these subjects carry enough information to keep in ",
      "the analysis."
    )
  )

  invisible(NULL)
}
