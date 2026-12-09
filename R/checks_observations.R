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
  issue[which(is_dose & mdv == 0)] <- "dose record with MDV = 0"
  issue[which(is_dose & has_dv)] <- "dose record with a DV value"
  issue[which(mdv == 0 & is.na(dv))] <- "MDV = 0 with missing DV"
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
#' Flags quantifiable observations taken at or before the subject's first dose
#' (TIME <= 0 for subjects without a dose record) whose concentration exceeds
#' `thresholds$predose_cmax_frac` of that subject's highest post-dose
#' concentration for the same analyte / compartment.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `predose_cmax_frac`.
#' @return A partial check result.
#' @noRd
check_obs_predose <- function(data, thresholds) {
  time <- data$TIME
  evid <- data$EVID
  mdv <- data$MDV
  dv <- data$DV
  id <- as.character(data$ID)

  is_dose <- is_dose(evid) & !is.na(time)
  first_dose <- tapply(time[is_dose], id[is_dose], min)[id]
  first_dose[is.na(first_dose)] <- 0
  quant <- which(is_obs(evid) & mdv == 0 & !is.na(dv) & dv > 0 & !is.na(time))
  predose <- quant[time[quant] <= first_dose[quant]]
  if (length(predose) == 0) {
    return(result_pass("No quantifiable predose concentrations."))
  }

  key <- paste(id, obs_group(data))
  post <- setdiff(quant, predose)
  cmax <- tapply(dv[post], key[post], max)[key[predose]]
  ratio <- dv[predose] / as.numeric(cmax)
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
#' nominal time (analyte / compartment only when no nominal time is mapped),
#' using `thresholds$outlier_nmad`. Concentrations are divided by the subject's
#' reference dose (see `reference_dose()`) so that dose levels are comparable;
#' observations without one are then left out. Groups with fewer than
#' `thresholds$outlier_min_n`
#' observations are not assessed.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `outlier_nmad`.
#' @return A partial check result.
#' @noRd
check_obs_outliers <- function(data, thresholds) {
  evid <- data$EVID
  mdv <- data$MDV
  dv <- data$DV

  obs <- which(is_obs(evid) & mdv == 0 & !is.na(dv) & dv > 0)
  dose <- reference_dose(data)
  by_dose <- any(!is.na(dose[obs]))
  if (by_dose) {
    dv <- dv / dose
    obs <- obs[!is.na(dv[obs])]
  }

  by_time <- "NTIME" %in% names(data)
  since <- since_dose(data)
  by_tad <- !by_time && any(!is.na(since$time[obs]))
  grp <- obs_group(data)
  if (by_time) {
    grp <- paste(grp, data$NTIME)
  } else {
    elapsed <- if (by_tad) since$time else data$TIME
    band <- ifelse(elapsed > 0, round(log2(elapsed)), -Inf)
    grp <- paste(grp, if (by_tad) since$first, band)
  }
  groups <- split(obs, grp[obs])
  groups <- groups[lengths(groups) >= thresholds$outlier_min_n]
  if (length(groups) == 0) {
    return(result_skip(
      "Too few quantifiable observations for outlier detection."
    ))
  }
  flagged <- sort(unlist(lapply(groups, function(i) {
    i[robust_outliers(log(dv[i]), thresholds$outlier_nmad)]
  }), use.names = FALSE))

  scope <- paste0(
    if (by_dose) "dose-normalized ",
    "concentration outlier(s) relative to ",
    if (by_time) {
      "their nominal time point"
    } else if (by_tad) {
      "observations at a similar time after dose"
    } else if ("TIME" %in% names(data)) {
      "observations at a similar time"
    } else {
      "the dataset"
    }
  )
  if (length(flagged) == 0) {
    return(result_pass(paste0("No ", scope, ".")))
  }
  records <- tibble::as_tibble(data[flagged, , drop = FALSE])
  if (by_dose) {
    records$dose_normalized_dv <- dv[flagged]
  }
  result_flag(
    message = paste0(
      length(flagged), " ", scope,
      " (robust |z| > ", thresholds$outlier_nmad, ")."
    ),
    n_flagged = length(flagged),
    flagged_records = records,
    subject_list = tibble::tibble(ID = unique(data$ID[flagged]))
  )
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
    return(result_pass(
      paste0(sum(is_blq), " BLQ record(s); no LLOQ variable to cross-check.")
    ))
  }
  dv <- data$DV
  mdv <- data$MDV
  lloq <- suppressWarnings(as.numeric(data[[lloq_col]]))

  issue <- rep(NA_character_, nrow(data))
  issue[which(is_blq & dv > lloq)] <- "marked BLQ but DV above LLOQ"
  issue[
    which(!is_blq & mdv == 0 & dv < lloq)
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
  evid <- if ("EVID" %in% names(data)) {
    data$EVID
  } else {
    rep(0, nrow(data))
  }
  is_blq <- is_positive_flag(data[[flag_col]])
  grp <- obs_group(data)

  flagged <- integer(0)
  for (idx in split(seq_len(nrow(data)), data$ID)) {
    idx <- idx[order(time[idx])]
    interval <- cumsum(evid[idx] %in% c(1, 4))
    is_obs <- evid[idx] %in% 0
    key <- paste(grp[idx], interval)[is_obs]
    for (obs in split(idx[is_obs], key)) {
      quant <- which(!is_blq[obs])
      if (length(quant) < 2) next
      inside <- seq_along(obs) > min(quant) & seq_along(obs) < max(quant)
      flagged <- c(flagged, obs[inside & is_blq[obs]])
    }
  }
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
  evid <- data$EVID
  mdv <- data$MDV
  dv <- data$DV
  quant <- is_obs(evid) & mdv %in% 0 & !is.na(dv)
  keys <- intersect(c("ID", "OCC"), names(data))

  counts <- unique(data[, keys, drop = FALSE])
  grp <- do.call(paste, c(data[, keys, drop = FALSE], sep = "_"))
  n_quant <- tapply(quant, grp, sum)
  counts$n_quantifiable <- as.integer(
    n_quant[do.call(paste, c(counts[, keys, drop = FALSE], sep = "_"))]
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
      "Flags MDV = 0 with a missing DV, observation records with MDV = 1 ",
      "that still carry a non-zero DV, and dose records (EVID 1 or 4) ",
      "that carry a non-zero DV or MDV = 0."
    ),
    guidance = paste0(
      "Set MDV = 1 wherever DV must be ignored, and remove DV from dose ",
      "records. NONMEM requires MDV = 1 on dose records."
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
      "divided by the amount of the subject's most recent dose, so that ",
      "dose levels are comparable; observations of subjects without a ",
      "dose record are not assessed."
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
    id = "CORE-OBS-004",
    fn = check_obs_predose,
    title = "Predose Concentration Descriptive Review",
    domain = "observations",
    severity = "Medium",
    min_vars = c("ID", "TIME", "EVID", "MDV", "DV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "Flags a quantifiable observation taken at or before the subject's ",
      "first dose whose concentration exceeds the predose cutoff (default ",
      "5%) of that subject's highest post-dose concentration."
    ),
    guidance = paste0(
      "Check for carryover from a previous period, a wrong sample time, ",
      "or a sample swap. Bioequivalence guidance uses the same 5% of Cmax ",
      "criterion."
    )
  )

  register_check(
    id = "CORE-OBS-002",
    fn = check_obs_blq_consistency,
    title = "BLQ/CENS/LLOQ Internal Consistency",
    domain = "observations",
    severity = "Critical",
    min_vars = c("DV", "MDV"),
    requires = c("CORE-STRUCT-001", "CORE-OBS-001"),
    rule = paste0(
      "The variable mapped to BLQ marks a record as below the limit of ",
      "quantification; it can be a BLQ flag or CENS, the censoring ",
      "indicator used by likelihood-based BLQ methods such as M3. Flags ",
      "marked records whose DV is above LLOQ, and unmarked observations ",
      "with MDV = 0 whose DV is below LLOQ."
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
    min_vars = c("ID", "TIME", "DV"),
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
      "Flags subjects, or subject-occasions when OCC exists, with fewer ",
      "quantifiable observations (MDV = 0, non-missing DV) than the ",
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
