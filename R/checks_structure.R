#' CORE-STRUCT-001: Core NONMEM variable presence
#'
#' Checks whether the core modeling variables are present. When one is absent it
#' is reported so dependent checks can be skipped by the runner. An `MDV` that
#' `prepare_dataset()` worked out is reported as missing all the same.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused; kept for a uniform signature).
#' @param dataset The prepared dataset, for the variables it worked out.
#' @return A partial check result.
#' @noRd
check_struct_core_variables <- function(data, thresholds, dataset = NULL) {
  core <- c("ID", "TIME", "EVID", "MDV", "DV", "AMT")
  derived <- intersect(core, dataset$derived)
  missing <- core[!core %in% names(data) | core %in% derived]
  if (length(missing) == 0) {
    return(result_pass(
      "All core NONMEM variables present (ID, TIME, EVID, MDV, DV, AMT)."
    ))
  }
  result_flag(
    message = paste0(
      "Missing core variable(s): ", paste(missing, collapse = ", "), ".",
      if ("EVID" %in% derived) " EVID inferred from separate AMT and DV rows.",
      if ("MDV" %in% derived) {
        paste0(
          " For the other checks MDV was taken from EVID: 0 on observation ",
          "records, 1 on all others."
        )
      }
    ),
    n_flagged = length(missing),
    summary_table = tibble::tibble(
      variable = missing,
      status = ifelse(
        missing %in% derived,
        ifelse(missing == "EVID", "from AMT and DV", "taken from EVID"),
        "missing"
      )
    )
  )
}

#' CORE-STRUCT-005: Duplicate records
#'
#' Flags records that duplicate a common key (`ID`, `TIME`, `EVID`, plus
#' `CMT`/`DVID`/`OCC`/`PERIOD`/`DOSNO` when present), labelling each as an exact
#' duplicate row or as the same key with different values.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_struct_duplicate_records <- function(data, thresholds) {
  keys <- intersect(
    c("ID", "TIME", "EVID", "DRUGID", "CMT", "DVID", "OCC", "PERIOD", "DOSNO"),
    names(data)
  )
  key_tbl <- data[, keys, drop = FALSE]
  dup <- is.finite(data$TIME) &
    (duplicated(key_tbl) | duplicated(key_tbl, fromLast = TRUE))
  n <- sum(dup)
  if (n == 0) {
    return(result_pass("No duplicate keys detected."))
  }
  # Rows that are equal share their key, so only those are compared in full.
  full <- data[dup, setdiff(names(data), ".rowid"), drop = FALSE]
  exact <- duplicated(full) | duplicated(full, fromLast = TRUE)
  flagged <- tibble::as_tibble(data[dup, , drop = FALSE])
  flagged$duplicate_type <- ifelse(
    exact, "exact duplicate row", "same key, different values"
  )
  # Keep every collision. Only identical, non-observed auxiliary events
  # (apart from a unique sequence number) qualify for lower priority.
  grid <- flagged$EVID %in% 2 & flagged[["MDV"]] %in% c(1, 101)
  if (!length(grid)) grid <- rep(FALSE, n)
  if (any(grid)) {
    fields <- c("AMT", "DV", "RATE", "DUR", "SS", "II", "ADDL")
    for (v in intersect(fields, names(full))) {
      grid <- grid & (is.na(full[[v]]) | full[[v]] == 0)
    }
    if ("CMT" %in% names(full)) {
      compartment <- to_number(full$CMT)
      grid <- grid & is.finite(compartment) & compartment >= 0
    }
    groups <- dplyr::group_indices(dplyr::group_by(
      flagged, dplyr::across(dplyr::all_of(keys))
    ))
    if ("NUM" %in% names(full)) {
      ambiguous <- is.na(full$NUM) | duplicated(data.frame(groups, full$NUM))
      grid <- grid & !groups %in% groups[ambiguous & !exact]
      full$NUM <- NULL
    }
    conflict <- groups[!duplicated(full) & duplicated(groups)]
    grid <- grid & !groups %in% conflict
  }
  flagged$review_priority <- ifelse(grid, "Medium", "High")
  result <- result_flag(
    message = paste0(
      n, " record(s) share a duplicate key (",
      paste(keys, collapse = " + "), "): ", sum(exact),
      " exact duplicate row(s), ", sum(!exact),
      " with different values.",
      if (any(grid)) paste0(" ", sum(grid), " medium-priority grid events.")
    ),
    n_flagged = n,
    flagged_records = flagged
  )
  if (all(grid)) result$severity <- "Medium"
  result
}

#' CORE-STRUCT-002: Variable type and numeric parsability
#'
#' Flags expected-numeric variables that contain values which cannot be parsed
#' as numbers. The values are counted when the dataset is prepared, before they
#' are converted.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @param dataset The prepared dataset the check runs on; when `NULL`, the
#'   values of `data` are counted.
#' @return A partial check result.
#' @noRd
check_struct_numeric_parsable <- function(data, thresholds, dataset = NULL) {
  bad <- if (is.null(dataset)) {
    prepare_dataset(data[, setdiff(names(data), ".rowid")])$unparsable
  } else {
    dataset$unparsable
  }
  if (length(bad) == 0) {
    return(result_pass(
      "All expected numeric variables are parsable as numeric."
    ))
  }
  result_flag(
    message = paste0(
      "Non-numeric values in: ", paste(names(bad), collapse = ", "), "."
    ),
    n_flagged = sum(bad),
    summary_table = tibble::tibble(
      variable = names(bad), n_unparsable = unname(bad)
    )
  )
}

#' CORE-STRUCT-003: EVID value validity
#'
#' Flags records whose EVID is missing or outside the standard set 0, 1, 2, 3,
#' 4.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_struct_evid_validity <- function(data, thresholds) {
  evid <- data$EVID
  invalid <- !(evid %in% c(0, 1, 2, 3, 4))
  n <- sum(invalid)
  if (n == 0) {
    return(result_pass("EVID contains only standard values (0-4)."))
  }
  result_flag(
    message = paste0(n, " record(s) with a missing or invalid EVID."),
    n_flagged = n,
    flagged_records = tibble::as_tibble(data[invalid, , drop = FALSE])
  )
}

#' CORE-STRUCT-004: Observed record and dose record counts
#'
#' Descriptive record-count summary that feeds the Overview dashboard.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_struct_record_counts <- function(data, thresholds) {
  evid <- data$EVID
  summary <- tibble::tibble(
    metric = c("subjects", "records", "observations", "doses"),
    value = c(
      dplyr::n_distinct(data$ID, na.rm = TRUE),
      nrow(data),
      sum(is_obs(evid), na.rm = TRUE),
      sum(is_dose(evid), na.rm = TRUE)
    )
  )
  result_pass(
    message = paste0(
      summary$value[1], " subjects, ", nrow(data), " records (",
      summary$value[3], " observations, ", summary$value[4], " doses)."
    ),
    summary_table = summary
  )
}

#' CORE-STRUCT-006: Missingness by event type
#'
#' Summarizes missing values per variable and event type (dose, observation,
#' other) and flags missingness that is not expected: `ID`, `TIME`, `EVID`, or
#' `MDV` on any record, `AMT` on dose records, and covariates on any record.
#' Internal bookkeeping columns (prefixed with `.`) are excluded.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_struct_missingness <- function(data, thresholds) {
  cols <- grep("^\\.", names(data), value = TRUE, invert = TRUE)
  evid <- data$EVID
  event <- ifelse(
    is_dose(evid), "dose", ifelse(is_obs(evid), "observation", "other")
  )
  always <- c(
    "ID", "TIME", "EVID", "MDV",
    covariates(data)$continuous, covariates(data)$categorical
  )

  tab <- dplyr::bind_rows(lapply(cols, function(v) {
    miss <- is.na(data[[v]])
    if (!is.numeric(data[[v]])) {
      miss <- miss | trimws(as.character(data[[v]])) == ""
    }
    n_missing <- tapply(miss, event, sum)
    n_records <- tapply(miss, event, length)
    event_type <- names(n_missing)
    tibble::tibble(
      variable = v,
      event_type = event_type,
      n_missing = as.integer(n_missing),
      pct_missing = round(100 * n_missing / as.numeric(n_records), 1),
      unexpected = v %in% always | (v == "AMT" & event_type == "dose")
    )
  }))
  tab <- tab[tab$n_missing > 0, ]
  tab <- tab[order(!tab$unexpected, -tab$n_missing), ]

  bad <- tab[tab$unexpected, ]
  if (nrow(bad) == 0) {
    return(result_pass(
      message = paste0(
        length(unique(tab$variable)),
        " variable(s) contain missing values, all expected for the event type."
      ),
      summary_table = tab
    ))
  }
  result_flag(
    message = paste0(
      "Unexpected missing values in: ",
      paste(unique(bad$variable), collapse = ", "), "."
    ),
    n_flagged = length(unique(bad$variable)),
    summary_table = tab
  )
}

#' CORE-STRUCT-007: EVID=4 uniqueness within subject and period
#'
#' When reset-dose records (EVID = 4) are present, flags subjects (or
#' subject-periods, when an occasion/period/dose-number variable exists) that
#' carry more than one reset record, for review.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_struct_evid4_uniqueness <- function(data, thresholds) {
  evid <- data$EVID
  resets <- which(evid == 4)
  if (length(resets) == 0) {
    return(result_skip("No EVID=4 reset-dose records present."))
  }

  period_var <- intersect(c("OCC", "PERIOD", "DOSNO"), names(data))[1]
  key <- if (is.na(period_var)) {
    as.character(data$ID[resets])
  } else {
    paste(data$ID[resets], data[[period_var]][resets], sep = "_")
  }

  counts <- table(key)
  dup_keys <- names(counts)[counts > 1]
  if (length(dup_keys) == 0) {
    return(result_pass(
      "Each subject/period has at most one EVID=4 reset record."
    ))
  }
  flagged <- resets[key %in% dup_keys]
  result_flag(
    message = paste0(
      length(flagged),
      " EVID=4 record(s) in subjects/periods with multiple resets."
    ),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' CORE-STRUCT-008: Subject records contiguous
#'
#' Reads the dataset in row order and flags subjects whose records form more
#' than one block. NONMEM starts a new individual each time `ID` changes, so a
#' subject that reappears later is read as two individuals. Records with a
#' missing `ID` are ignored.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result. The flagged records are the first record of
#'   each block after a subject's first one.
#' @noRd
check_struct_id_contiguous <- function(data, thresholds) {
  rows <- which(!is.na(data$ID))
  id <- data$ID[rows]
  starts <- c(TRUE, id[-1] != id[-length(id)])[seq_along(id)]
  again <- starts & duplicated(id)
  if (!any(again)) {
    return(result_pass("The records of each subject are contiguous."))
  }
  split_ids <- unique(id[again])
  n_blocks <- tapply(starts, as.character(id), sum)[as.character(split_ids)]
  result_flag(
    message = paste0(
      length(split_ids), " subject(s) whose records are not contiguous; ",
      "NONMEM would read each block as a separate individual."
    ),
    n_flagged = length(split_ids),
    flagged_records = tibble::as_tibble(data[rows[again], , drop = FALSE]),
    subject_list = tibble::tibble(
      ID = split_ids, n_blocks = as.integer(n_blocks)
    )
  )
}

#' Register the structure checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_structure_checks <- function() {
  register_check(
    id = "CORE-STRUCT-001",
    fn = check_struct_core_variables,
    title = "Core NONMEM Variable Presence",
    domain = "structure",
    severity = "Critical",
    profile = FALSE,
    unit = "variable",
    min_vars = character(),
    rule = paste0(
      "ID, TIME, EVID, MDV, DV, and AMT must all be present after ",
      "variable mapping."
    ),
    guidance = paste0(
      "Map the missing variable on the Data tab, or add it to the ",
      "dataset. Checks that need it are skipped until then, except for ",
      "MDV, which is taken from EVID (0 on observation records, 1 on all ",
      "others) so that they can run."
    )
  )

  register_check(
    id = "CORE-STRUCT-002",
    fn = check_struct_numeric_parsable,
    title = "Variable Type and Numeric Parsability",
    domain = "structure",
    severity = "Critical",
    profile = FALSE,
    unit = "value",
    min_vars = character(),
    rule = paste0(
      "ID, TIME, NTIME, EVID, MDV, DV, AMT, RATE, DUR, II, ADDL, SS, CMT, ",
      "and DVID must contain only values that parse as numbers. NONMEM ",
      "cannot read character values in these items."
    ),
    guidance = paste0(
      "Look for text placeholders such as 'BLQ' or '<LLOQ' and for ",
      "character subject identifiers. Recode them to numeric values; map ",
      "a numeric ID rather than USUBJID."
    )
  )

  register_check(
    id = "CORE-STRUCT-003",
    fn = check_struct_evid_validity,
    title = "EVID Value Validity",
    domain = "structure",
    severity = "Critical",
    min_vars = "EVID",
    rule = paste0(
      "EVID must be 0 (observation), 1 (dose), 2 (other), 3 (reset), or 4 ",
      "(reset and dose). Missing EVID is also flagged."
    ),
    guidance = paste0(
      "Correct the event type in the dataset programming; other values ",
      "make NONMEM stop or misread the record."
    )
  )

  register_check(
    id = "CORE-STRUCT-004",
    fn = check_struct_record_counts,
    title = "Observed Record and Dose Record Counts",
    domain = "structure",
    severity = "Medium",
    profile = FALSE,
    kind = "summary",
    min_vars = c("ID", "EVID"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Descriptive count of subjects, records, observations (EVID 0), and ",
      "doses (EVID 1 or 4). Never flags."
    ),
    guidance = "Compare the counts with the analysis plan and the source data."
  )

  register_check(
    id = "CORE-STRUCT-005",
    fn = check_struct_duplicate_records,
    title = "Duplicate Records",
    domain = "structure",
    severity = "High",
    min_vars = c("ID", "TIME", "EVID"),
    requires = "CORE-STRUCT-001",
    rule = paste0(
      "Flags records sharing the same ID, TIME, EVID and, when present, ",
      "DRUGID, CMT, DVID, OCC, PERIOD, DOSNO. Each is an exact row ",
      "or as the same key with different values (for example a different ",
      "DV or AMT). Identical non-observed EVID 2 rows without dose or ",
      "concentration values, apart from a unique NUM, receive medium priority."
    ),
    guidance = paste0(
      "Review duplicates against the source. Distinguish repeated samples ",
      "and doses from auxiliary grid events. Confirm compartment and model ",
      "state changes before removing any event."
    )
  )

  register_check(
    id = "CORE-STRUCT-006",
    fn = check_struct_missingness,
    title = "Missingness by Event Type",
    domain = "structure",
    severity = "Medium",
    profile = FALSE,
    unit = "variable",
    min_vars = c("EVID", "MDV"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Summarizes missing values per variable and event type. Flags only ",
      "missingness that is not expected: ID, TIME, EVID, or MDV on any ",
      "record, AMT on dose records, and covariates on any record. Missing ",
      "DV on dose records and missing AMT on observation records are ",
      "expected."
    ),
    guidance = paste0(
      "Fill or impute unexpected missing values before modeling; NONMEM ",
      "reads a blank covariate as zero."
    )
  )

  register_check(
    id = "CORE-STRUCT-007",
    fn = check_struct_evid4_uniqueness,
    title = "EVID=4 Uniqueness Within Subject and Period",
    domain = "structure",
    severity = "High",
    min_vars = c("ID", "EVID"),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Flags subjects, or subject-periods when OCC, PERIOD, or DOSNO ",
      "exists, with more than one EVID = 4 record."
    ),
    guidance = paste0(
      "Confirm each reset is intended, for example one per crossover ",
      "period. Unintended resets wipe the amounts in all compartments."
    )
  )

  register_check(
    id = "CORE-STRUCT-008",
    fn = check_struct_id_contiguous,
    title = "Subject Records Contiguous",
    domain = "structure",
    severity = "Critical",
    unit = "subject",
    min_vars = "ID",
    rule = paste0(
      "Reads records in dataset row order, without sorting, and flags a ",
      "subject whose ID appears again after records of another subject. ",
      "The flagged records are where each later block starts."
    ),
    guidance = paste0(
      "Sort the dataset so that all records of a subject are together. ",
      "NONMEM starts a new individual each time ID changes, so a split ",
      "subject is modeled as several individuals. If the blocks are ",
      "different subjects sharing an ID, see CORE-INT-001."
    )
  )

  invisible(NULL)
}
