#' Supported study rule templates
#'
#' `r lifecycle::badge("experimental")`
#'
#' Each template tests a specific assertion, not all possible requirements
#' in a checklist domain. No template accepts R code. See the package guide
#' for time origins and matching conventions.
#'
#' @return A data frame with template names, enhanced check IDs, default fields
#'   and the meaning of the semicolon-separated `values` argument.
#' @export
#' @examples
#' study_rule_catalogue()
study_rule_catalogue <- function() {
  spec <- function(id, field, meaning) c(paste0("ENH-", id), field, meaning)
  entries <- list(
    study_type = spec("STUDYTYPE-001", "", "Expected inferred study type"),
    steady_state = spec("DOSE-004", "SS", "Allowed SS codes on selected doses"),
    occasion = spec("OCC-001", "OCC", "Allowed occasion, period or dose codes"),
    period_time = spec("OCC-001", "TIME", "Lower;upper time per period"),
    min_samples = spec("OBS-007", "DV", "Minimum quantified samples per group"),
    change = spec("COV-009", "", "Maximum fractional change;maximum time gap"),
    concentration = spec("CMP-004", "DV", "Lower;upper for quantified DV"),
    assay_limit = spec("CMP-004", "LLOQ", "Allowed LLOQ values"),
    required = spec("SPEC-001", "", "Nonmissing variable; leave values empty"),
    type = spec("SPEC-002", "", "numeric, character or logical in raw input"),
    length = spec("SPEC-002", "", "Maximum raw text length"),
    metadata = spec("SPEC-002", "", "Raw label or format.sas;expected"),
    position = spec("SPEC-002", "", "One-based position in raw input"),
    codes = spec("SPEC-002", "", "Allowed values"),
    key = spec("SPEC-003", "", "Unique nonmissing group key; no values"),
    dose = spec("PROT-001", "AMT", "Allowed doses and adjustments"),
    interval = spec("PROT-002", "TIME", "Dose interval with ADDL schedules"),
    duration = spec("PROT-003", "DUR", "Infusion duration; check AMT/RATE"),
    sample_window = spec("PROT-004", "TIME", "NTIME;early;late offsets"),
    predose = spec("PROT-005", "TIME", "Minimum;maximum lead to next dose"),
    washout = spec("PROT-006", "PERIOD", "Minimum gap on a common time axis"),
    blq = spec("SPEC-004", "DV", "Allowed censored values, NA or HALF_LLOQ"),
    exclusion = spec("SPEC-005", "MDV", "Allowed values for selected records"),
    imputation = spec("SPEC-006", "", "Expected values for selected records"),
    compartment = spec("SPEC-007", "CMT", "Allowed compartment or DVID codes"),
    eligibility = spec("PROT-007", "", "Lower;upper, inclusive"),
    baseline = spec("SPEC-008", "", "Source field;lower time;upper time"),
    locf = spec("SPEC-008", "", "Source field;maximum elapsed time"),
    unit_code = spec("SPEC-009", "", "Allowed study-specific unit codes"),
    design = spec("PROT-008", "", "Allowed study-specific design codes"),
    source_match = spec("SRC-001", "", "Source field for a one-to-one key join")
  )
  tab <- do.call(rbind, entries)
  data.frame(
    kind = names(entries), check_id = tab[, 1], field = tab[, 2],
    meaning = tab[, 3], row.names = NULL, stringsAsFactors = FALSE
  )
}

#' @noRd
rule_fields <- function() {
  c(
    "kind", "field", "values", "unit", "where", "group", "tolerance",
    "line", "quote"
  )
}

#' @noRd
tokens <- function(x) {
  if (!nzchar(x)) {
    return(character())
  }
  trimws(strsplit(x, ";", fixed = TRUE)[[1]])
}

#' @noRd
valid_field <- function(x) {
  all(grepl("^[A-Za-z][A-Za-z0-9_]{0,63}$", x))
}

#' @noRd
key_pairs <- function(x, condition = FALSE) {
  if (!nzchar(x)) {
    return(stats::setNames(character(), character()))
  }
  if (grepl("[;=]$", x) || any(endsWith(tokens(x), "="))) {
    stop("Expected field=value pairs.")
  }
  pieces <- strsplit(tokens(x), "=", fixed = TRUE)
  if (any(lengths(pieces) != 2L)) stop("Expected field=value pairs.")
  names <- trimws(vapply(pieces, `[[`, character(1), 1))
  values <- trimws(vapply(pieces, `[[`, character(1), 2))
  if (!valid_field(names) || anyDuplicated(names) || any(!nzchar(values)) ||
        (!condition && !valid_field(values))) {
    stop("Invalid field mapping.")
  }
  stats::setNames(values, names)
}

#' @noRd
rule_numbers <- function(values, expected = NULL) {
  v <- suppressWarnings(as.numeric(values))
  if (!length(v) || any(!is.finite(v)) ||
        (!is.null(expected) && length(v) != expected)) {
    stop("Invalid numeric rule values.")
  }
  v
}

#' @noRd
validate_parameters <- function(rule) {
  kind <- rule$kind
  v <- tokens(rule$values)
  groups <- tokens(rule$group)
  if (any(!nzchar(v)) || grepl(";$", rule$values) || length(v) > 50L) {
    stop("Invalid list of expected values.")
  }
  if (kind == "source_match") {
    keys <- key_pairs(rule$group)
    if (!length(keys) || length(v) != 1L || !valid_field(v) ||
          anyDuplicated(unname(keys))) {
      stop("Provide unique source keys.")
    }
  } else if (!valid_field(groups) || anyDuplicated(groups) ||
               endsWith(rule$group, ";")) {
    stop("Invalid grouping fields.")
  }
  if (kind == "key" && !length(groups)) stop("Provide at least one key.")
  key_pairs(rule$where, condition = TRUE)
  if (!kind %in% c("required", "key") && !length(v)) stop("Supply values.")
  if (kind %in% c("required", "key") && length(v)) stop("Unexpected values.")
  if (kind == "type" && (length(v) != 1L ||
                           !v %in% c("numeric", "character", "logical"))) {
    stop("Invalid type.")
  }
  if (kind == "metadata" && (length(v) != 2L ||
                               !v[1] %in% c("label", "format.sas"))) {
    stop("Invalid metadata.")
  }
  if (kind == "study_type" && (!all(v %in% c(
    "Single Dose", "Multiple Dose", "IV", "Multi-analyte", "Integrated"
  )) || nzchar(rule$where))) {
    stop("Invalid study type or filter.")
  }
  if (kind %in% c("min_samples", "length", "position")) {
    x <- rule_numbers(v, 1)
    if (x < 1 || x %% 1 != 0) stop("Expected a positive integer.")
  }
  if (kind %in% c("dose", "assay_limit", "interval", "duration", "washout")) {
    x <- rule_numbers(v)
    if (any(x <= 0) || (length(x) > 1 && !kind %in% c("dose", "assay_limit"))) {
      stop("Invalid dose, limit or duration.")
    }
  }
  if (kind %in% c("eligibility", "concentration", "period_time", "predose")) {
    x <- rule_numbers(v, 2)
    if (x[2] < x[1] || (kind == "predose" && x[1] < 0)) stop("Invalid bounds.")
  }
  if (kind == "sample_window" && any(rule_numbers(v, 3)[2:3] < 0)) {
    stop("Window offsets must be nonnegative.")
  }
  if (kind == "change" && any(rule_numbers(v, 2) < 0)) {
    stop("Negative change limit or time gap.")
  }
  if (kind %in% c("baseline", "locf")) {
    if (!valid_field(v[1]) || identical(v[1], rule$field)) {
      stop("Use a separate source field.")
    }
    x <- rule_numbers(v[-1], if (kind == "baseline") 2 else 1)
    if ((length(x) == 1 && x < 0) || (length(x) == 2 && x[1] > x[2])) {
      stop("Invalid derivation window.")
    }
  }
  numeric_unit <- c(
    "period_time", "change", "concentration", "assay_limit", "dose",
    "interval", "duration", "sample_window", "predose", "washout",
    "eligibility", "baseline", "locf"
  )
  if (kind %in% numeric_unit && !nzchar(rule$unit)) stop("Specify a unit.")
  if (nzchar(rule$unit) && !grepl("^[A-Za-z0-9%./^_-]+$", rule$unit)) {
    stop("Invalid unit label.")
  }
  if (kind == "steady_state" && !all(v %in% as.character(0:3))) {
    stop("Invalid steady-state code.")
  }
  invisible(TRUE)
}
