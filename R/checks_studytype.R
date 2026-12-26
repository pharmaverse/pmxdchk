#' Infer likely study type(s) from an NMPK dataset
#'
#' Data-driven inference for `CORE-STUDYTYPE-001`, following the *Study Type
#' Map* sheet of the QC checklist. Operates on a dataset already mapped to
#' canonical variable names. The result is a description of the dataset; it
#' does not decide which checks run.
#'
#' A dosing variable counts only when it carries a value: `ADDL`, `II`, `SS`,
#' `RATE`, and `DUR` must hold at least one non-missing value other than zero,
#' and an occasion variable (`OCC`, `DOSNO`, `PERIOD`) more than one value.
#' Multiple observed DVID, ANALYTE or DRUGID values suggest several analytes.
#' Multiple matching dosing and observation compartments are a weaker signal
#' when no product key is supplied. Confirm their meaning against the data.
#'
#' @param data A data frame with canonical variable names.
#' @return A tibble with columns `study_type`, `applicable` (logical), `reason`.
#' @export
#' @examples
#' df <- data.frame(
#'   ID = c(1, 1, 2, 2), TIME = c(0, 1, 0, 1), EVID = c(1, 0, 1, 0),
#'   AMT = c(100, 0, 100, 0), ADDL = c(5, NA, 5, NA), II = c(24, NA, 24, NA)
#' )
#' infer_study_type(df)
infer_study_type <- function(data) {
  nms <- names(data)
  has <- function(v) all(v %in% nms)
  populated <- function(v) {
    if (!has(v)) {
      return(FALSE)
    }
    x <- trimws(as.character(data[[v]]))
    num <- suppressWarnings(as.numeric(x))
    any(!is.na(x) & x != "" & (is.na(num) | num != 0))
  }
  varies <- function(v) has(v) && dplyr::n_distinct(data[[v]], na.rm = TRUE) > 1
  any_of <- function(vars, test) any(vapply(vars, test, logical(1)))

  dose_rows <- if (has("EVID")) {
    data$EVID %in% c(1, 4)
  } else {
    rep(FALSE, nrow(data))
  }
  doses_per_id <- if (has("ID") && any(dose_rows & !is.na(data$ID))) {
    max(table(data$ID[dose_rows]))
  } else {
    NA_integer_
  }

  multiple_signals <- c(
    if (any_of(c("ADDL", "II", "SS"), populated)) "ADDL/II/SS populated",
    if (any_of(c("OCC", "DOSNO", "PERIOD"), varies)) {
      "more than one occasion, dose number, or period"
    },
    if (!is.na(doses_per_id) && doses_per_id > 1) {
      "repeated dose records per subject"
    }
  )
  is_multiple <- length(multiple_signals) > 0
  is_single <- !is_multiple && !is.na(doses_per_id) && doses_per_id <= 1

  iv_signals <- c(
    if (any_of(c("RATE", "DUR"), populated)) "RATE/DUR populated",
    if (has("RATE") && any(data$RATE == -2, na.rm = TRUE)) {
      "RATE = -2 convention"
    }
  )
  obs_rows <- if (has("EVID")) data$EVID %in% 0 else rep(TRUE, nrow(data))
  multi_signals <- character()
  for (key in intersect(c("DVID", "DRUGID", "ANALYTE"), nms)) {
    if (dplyr::n_distinct(known_ids(data[[key]][obs_rows]), na.rm = TRUE) > 1) {
      multi_signals <- c(
        multi_signals, paste("multiple", key, "groups among observations")
      )
    }
  }
  if (!length(multi_signals) &&
        has(c("ID", "TIME", "EVID", "CMT")) && dose_histories(data)$inferred) {
    multi_signals <- "multiple matching dose and sample CMTs; confirm mapping"
  }
  studies <- known_ids(data[["STUDYID"]])
  integ_signals <- if (dplyr::n_distinct(studies, na.rm = TRUE) > 1) {
    "multiple STUDYID values"
  } else {
    character()
  }

  reason_or <- function(signals) {
    if (length(signals) > 0) {
      paste(signals, collapse = "; ")
    } else {
      "Not indicated."
    }
  }

  tibble::tibble(
    study_type = c(
      "All", "Single Dose", "Multiple Dose", "IV", "Multi-analyte", "Integrated"
    ),
    applicable = c(
      TRUE, is_single, is_multiple,
      length(iv_signals) > 0, length(multi_signals) > 0,
      length(integ_signals) > 0
    ),
    reason = c(
      "Always applicable to a readable dataset.",
      if (is_single) {
        "At most one dose record per subject."
      } else {
        "Not indicated."
      },
      reason_or(multiple_signals),
      reason_or(iv_signals),
      reason_or(multi_signals),
      reason_or(integ_signals)
    )
  )
}

#' CORE-STUDYTYPE-001: Study type inference and user confirmation
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result carrying the inference table.
#' @noRd
check_study_type <- function(data, thresholds) {
  inferred <- infer_study_type(data)
  applicable <- inferred$study_type[inferred$applicable]
  result_pass(
    message = paste0(
      "Inferred study type(s): ", paste(applicable, collapse = ", "), "."
    ),
    summary_table = inferred
  )
}

#' Register the studytype checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_studytype_checks <- function() {
  register_check(
    id = "CORE-STUDYTYPE-001",
    fn = check_study_type,
    title = "Study Type Inference",
    domain = "studytype",
    severity = "Critical",
    profile = FALSE,
    kind = "summary",
    min_vars = character(),
    rule = paste0(
      "Infers study type from the data: a non-zero ADDL, II, or SS, more ",
      "than one occasion (OCC, DOSNO, PERIOD), or repeated dose records ",
      "indicate multiple dose; a non-zero RATE or DUR indicates IV. Multiple ",
      "observed DVID, DRUGID or ANALYTE values or multiple matching dose ",
      "and observation compartments suggest more than one analyte; ",
      "more than one STUDYID indicates an integrated dataset. A variable ",
      "that is present but empty or all zero does not count."
    ),
    guidance = paste0(
      "Confirm product mapping. A CMT need not identify a drug. ",
      "The study type is a description; ",
      "every check decides from the data whether it applies."
    )
  )

  invisible(NULL)
}
