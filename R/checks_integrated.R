#' Ignore unknown study or subject identifiers in cross-study comparisons
#'
#' @param x A vector of identifiers.
#' @return Character identifiers with blank entries set to NA.
#' @noRd
known_ids <- function(x) {
  x <- as.character(x)
  x[trimws(x) %in% ""] <- NA_character_
  x
}

#' CORE-INT-001: Subject ID uniqueness across studies
#'
#' The NONMEM `ID` must identify exactly one subject. Flags an `ID` that maps to
#' more than one `USUBJID` or appears in more than one study, and a `USUBJID`
#' that maps to more than one `ID`.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_int_id_uniqueness <- function(data, thresholds) {
  keys <- intersect(c("STUDYID", "USUBJID"), names(data))
  keys <- keys[vapply(data[keys], function(x) {
    any(!is.na(known_ids(x)))
  }, logical(1))]
  if (length(keys) == 0) {
    return(result_skip("No STUDYID or USUBJID values present."))
  }
  id <- known_ids(data$ID)
  n_per <- function(x, by) {
    tapply(x, by, function(v) dplyr::n_distinct(v, na.rm = TRUE))
  }

  bad <- list()
  for (key in keys) {
    n <- n_per(known_ids(data[[key]]), id)
    hit <- names(n)[n > 1]
    if (length(hit) > 0) {
      bad[[key]] <- tibble::tibble(
        ID = hit, issue = paste0("ID maps to ", n[hit], " ", key, " values")
      )
    }
  }
  if ("USUBJID" %in% keys) {
    n <- n_per(id, known_ids(data$USUBJID))
    hit <- names(n)[n > 1]
    ids <- unique(id[!is.na(id) & data$USUBJID %in% hit])
    if (length(ids) > 0) {
      bad[["split"]] <- tibble::tibble(
        ID = ids, issue = "USUBJID maps to more than one ID"
      )
    }
  }

  if (length(bad) == 0) {
    return(result_pass(paste0(
      "ID is unique with respect to ", paste(keys, collapse = " and "), "."
    )))
  }
  tab <- dplyr::bind_rows(bad)
  result_flag(
    message = paste0(
      length(unique(tab$ID)), " ID(s) do not identify a single subject."
    ),
    n_flagged = length(unique(tab$ID)),
    summary_table = tab,
    subject_list = tibble::tibble(ID = unique(tab$ID))
  )
}

#' CORE-INT-002: Cross-study categorical coding consistency
#'
#' When STUDYID is present, flags categorical covariates whose value
#' vocabularies are disjoint between two studies, suggesting divergent coding.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_int_categorical <- function(data, thresholds) {
  if (!"STUDYID" %in% names(data)) {
    return(result_skip("No STUDYID variable present."))
  }
  study <- known_ids(data$STUDYID)
  if (dplyr::n_distinct(study, na.rm = TRUE) < 2) {
    return(result_skip("Fewer than two studies present."))
  }
  cats <- intersect(c("SEX", "RACE", "ETHNIC", "ROUTE"), names(data))
  if (length(cats) == 0) {
    return(result_skip("No categorical covariates to compare across studies."))
  }

  bad <- list()
  compared <- FALSE
  for (cv in cats) {
    sets <- tapply(
      known_ids(data[[cv]]), study,
      function(x) sort(unique(x[!is.na(x)]))
    )
    sets <- sets[vapply(sets, length, integer(1)) > 0]
    if (length(sets) < 2) next
    compared <- TRUE
    disjoint <- FALSE
    for (i in seq_len(length(sets) - 1)) {
      for (j in (i + 1):length(sets)) {
        if (length(intersect(sets[[i]], sets[[j]])) == 0) disjoint <- TRUE
      }
    }
    if (disjoint) {
      bad[[cv]] <- tibble::tibble(
        variable = cv, STUDYID = names(sets),
        values = vapply(sets, paste, character(1), collapse = ", ")
      )
    }
  }

  if (!compared) {
    return(result_skip("No comparable categorical covariates."))
  }
  if (length(bad) == 0) {
    return(result_pass(
      "Categorical covariate coding is consistent across studies."
    ))
  }
  result_flag(
    message = paste0(
      length(bad), " covariate(s) with divergent cross-study coding: ",
      paste(names(bad), collapse = ", "), "."
    ),
    n_flagged = length(bad),
    summary_table = dplyr::bind_rows(bad)
  )
}

#' Compare dose-normalized concentrations at shared sampling times
#'
#' @param data A mapped dataset with STUDYID.
#' @param thresholds The minimum group size and cross-study median ratio.
#' @return Study medians for comparable groups, or NULL.
#' @importFrom rlang .data
#' @noRd
study_concentrations <- function(data, thresholds) {
  if (!all(c("ID", "TIME", "EVID", "MDV", "DV", "AMT") %in% names(data))) {
    return(NULL)
  }
  since <- since_dose(data)
  nominal <- data[["NTIME"]] %||% rep(NA_real_, nrow(data))
  keep <- is_quantifiable(data) & data$DV > 0 & is.finite(since$time) &
    is.finite(since$amount) &
    !is.na(data$STUDYID) & nzchar(trimws(data$STUDYID))
  if (!any(keep)) {
    return(NULL)
  }
  # Give each subject one vote even when a sample is repeated.
  observations <- tibble::tibble(
    STUDYID = as.character(data$STUDYID),
    ID = data$ID,
    analyte = obs_group(data),
    phase = ifelse(since$first, "first dose", "later dose"),
    clock = ifelse(is.finite(nominal), "NTIME", "time after dose"),
    time = ifelse(is.finite(nominal), nominal, since$time),
    value = data$DV / since$amount
  )
  groups <- c("analyte", "phase", "clock", "time")
  observations <- observations[keep, ]
  subject_key <- c(groups, "STUDYID", "ID")
  if (anyDuplicated(observations[subject_key])) {
    observations <- observations |>
      dplyr::group_by(dplyr::across(dplyr::all_of(subject_key))) |>
      dplyr::summarise(value = median(.data$value), .groups = "drop")
  }
  # Actual times may be unique. Exclude undersized groups before aggregation.
  grouped <- dplyr::group_by(
    observations, dplyr::across(dplyr::all_of(c(groups, "STUDYID")))
  )
  sizes <- dplyr::group_size(grouped)[dplyr::group_indices(grouped)]
  if (!any(sizes >= thresholds$outlier_min_n)) {
    return(NULL)
  }
  medians <- grouped[sizes >= thresholds$outlier_min_n, ] |>
    dplyr::summarise(
      n_subjects = dplyr::n(), median = median(.data$value),
      .groups = "drop_last"
    ) |>
    dplyr::filter(dplyr::n() >= 2)
  if (!nrow(medians)) {
    return(NULL)
  }
  medians |>
    dplyr::mutate(
      variable = "DV/AMT",
      flagged = max(.data$median) / min(.data$median) >
        thresholds$study_median_fold,
      median = signif(.data$median, 4)
    ) |>
    dplyr::ungroup()
}

#' CORE-INT-003: Cross-study numeric distribution review
#'
#' Compare continuous covariates and dose-normalized concentrations between
#' studies. Dose amounts are tabulated for context.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds Uses study_median_fold and outlier_min_n.
#' @return A partial check result.
#' @importFrom stats median
#' @noRd
check_int_numeric <- function(data, thresholds) {
  if (!"STUDYID" %in% names(data)) {
    return(result_skip("No STUDYID variable present."))
  }
  study <- known_ids(data$STUDYID)
  if (dplyr::n_distinct(study, na.rm = TRUE) < 2) {
    return(result_skip("Fewer than two studies present."))
  }
  covs <- covariates(data)$continuous
  nums <- c(covs, intersect("AMT", names(data)))
  if (length(nums) == 0) {
    return(result_skip("No numeric variables to compare across studies."))
  }

  fold <- thresholds$study_median_fold
  tab <- dplyr::bind_rows(lapply(nums, function(cv) {
    x <- suppressWarnings(as.numeric(data[[cv]]))
    x[x <= 0] <- NA
    med <- tapply(x, study, function(v) median(v, na.rm = TRUE))
    med <- med[!is.na(med)]
    tibble::tibble(
      variable = cv, STUDYID = names(med), median = signif(as.numeric(med), 4),
      flagged = cv %in% covs && length(med) > 1 && max(med) / min(med) > fold
    )
  }))

  concentrations <- study_concentrations(data, thresholds)
  compared <- NROW(concentrations) > 0
  if (compared) {
    tab <- dplyr::bind_rows(tab, concentrations)
  } else if (!any(table(tab$variable[tab$variable %in% covs]) >= 2)) {
    return(result_skip("No comparable covariates or DV/AMT groups."))
  }
  note <- if (compared) "" else " No comparable DV/AMT groups."
  bad <- unique(tab$variable[tab$flagged])
  if (length(bad) == 0) {
    return(result_pass(
      paste0("Comparable study medians are within ", fold, "-fold.", note),
      summary_table = tab
    ))
  }
  result_flag(
    message = paste0(
      length(bad), " variable(s) exceed the ", fold,
      "-fold study median ratio (", paste(bad, collapse = ", "), ").", note
    ),
    n_flagged = length(bad),
    summary_table = tab
  )
}

#' Register the integrated checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_integrated_checks <- function() {
  register_check(
    id = "CORE-INT-001",
    fn = check_int_id_uniqueness,
    title = "Subject ID Uniqueness Across Studies",
    domain = "integrated",
    severity = "Critical",
    profile = FALSE,
    unit = "ID",
    min_vars = "ID",
    requires = "CORE-STRUCT-003",
    rule = paste0(
      "The numeric ID used by NONMEM must identify one subject: flags an ",
      "ID that maps to more than one USUBJID or appears in more than one ",
      "study, and a USUBJID that maps to more than one ID."
    ),
    guidance = paste0(
      "Re-derive ID so that it is unique across the pooled dataset. ",
      "NONMEM would otherwise merge different subjects into one ",
      "individual."
    )
  )

  register_check(
    id = "CORE-INT-002",
    fn = check_int_categorical,
    title = "Cross-Study Categorical Coding Consistency",
    domain = "integrated",
    severity = "High",
    profile = FALSE,
    unit = "variable",
    min_vars = "STUDYID",
    requires = "CORE-STRUCT-003",
    rule = paste0(
      "Flags SEX, RACE, ETHNIC, or ROUTE when two studies share no value ",
      "at all, for example M/F in one study and Male/Female in another. ",
      "Code-to-label mapping is covered by CORE-COV-002."
    ),
    guidance = "Harmonize the coding across studies before pooling."
  )

  register_check(
    id = "CORE-INT-003",
    fn = check_int_numeric,
    title = "Cross-Study Numeric Distribution Review",
    domain = "integrated",
    severity = "High",
    profile = FALSE,
    unit = "variable",
    min_vars = "STUDYID",
    requires = "CORE-STRUCT-003",
    rule = paste0(
      "Flags a study median ratio above the threshold (default 2-fold) ",
      "for continuous covariates or positive quantifiable DV/AMT. ",
      "Compares subject medians within analyte or compartment, first ",
      "or later dose and equal NTIME (otherwise exact time after dose). ",
      "Each DV/AMT group needs the minimum group size per study ",
      "(default 5 subjects). AMT is listed for context."
    ),
    guidance = paste0(
      "Check concentration, dose and covariate units. Review sampling ",
      "schedules, formulations, routes, nonlinear kinetics and population ",
      "differences before attributing a shift to a unit error."
    )
  )

  invisible(NULL)
}
