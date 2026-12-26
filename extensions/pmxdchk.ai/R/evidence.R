#' @noRd
evidence_scopes <- function() c("summary", "flagged", "subject")

#' @noRd
check_scope <- function(scope, ceiling) {
  levels <- evidence_scopes()
  if (!one_string(scope) || !scope %in% levels ||
        !one_string(ceiling) || !ceiling %in% levels ||
        match(scope, levels) > match(ceiling, levels)) {
    stop("Invalid scope or permission. Use summary, flagged or subject.")
  }
}

#' Select only numeric model inputs. Never copy a row with its attributes.
#' @noRd
local_records <- function(findings, check_id, scope, subject) {
  results <- attr(findings, "results", exact = TRUE)
  r <- results[[check_id]]
  data <- attr(findings, "dataset", exact = TRUE)$data
  target <- unique(r$flagged_records[[".rowid"]])
  target <- match(target, data[[".rowid"]], nomatch = 0L)
  target <- target[target > 0L]
  if (scope == "flagged") {
    if (!length(target)) stop("No flagged rows. Use summary scope.")
    candidates <- target
    rows <- utils::head(target, 10L)
  } else {
    if (!one_string(subject) || !subject %in% r$subjects ||
          subject %in% results[["CORE-INT-001"]]$subjects) {
      stop("Choose one affected, unambiguous ID.")
    }
    candidates <- which(as.character(data[["ID"]]) %in% subject)
    if (!length(candidates)) stop("No matching subject records.")
    hit <- which(candidates %in% target)
    anchor <- if (length(hit)) hit[1L] else 1L
    start <- max(1L, min(anchor - 7L, length(candidates) - 14L))
    rows <- utils::head(candidates[seq.int(start, length(candidates))], 15L)
  }
  fields <- intersect(
    c(
      "EVID", "AMT", "RATE", "DUR", "ADDL", "II", "SS", "MDV", "DV",
      "TIME", "NTIME", "LLOQ"
    ), names(data)
  )
  fields <- fields[vapply(data[fields], is.numeric, logical(1))]
  if (!length(fields)) stop("No numeric model inputs. Use summary scope.")
  values <- lapply(data[fields], function(x) {
    v <- as.numeric(x[rows])
    v[!is.finite(v)] <- NA_real_
    v
  })
  # A shared relative origin is meaningful only within a single ID.
  times <- intersect(c("TIME", "NTIME"), names(values))
  if (scope == "flagged") {
    values[times] <- NULL
  } else if (length(times)) {
    t <- unlist(values[times], use.names = FALSE)
    origin <- t[is.finite(t)][1L]
    for (field in times) values[[field]] <- values[[field]] - origin
  }
  if (!length(values)) stop("No eligible numeric fields. Use summary scope.")
  list(
    records = data.frame(
      flagged_row = rows %in% target, values, row.names = NULL,
      check.names = FALSE
    ),
    truncated = length(rows) < length(candidates),
    time_basis = if (scope == "subject") {
      "relative to first available time"
    } else {
      "time fields omitted"
    }
  )
}

#' Map only known outcomes; never forward a raw issue or dataset column.
#' @noRd
observed_branch <- function(findings, id) {
  d <- attr(findings, "results", exact = TRUE)[[id]]$flagged_records
  if (!NROW(d)) {
    return(NULL)
  }
  if (id == "CORE-DOSE-007") {
    if (all(c("SS", "EVID") %in% names(d)) && !anyNA(d$SS)) {
      if (all(!d$SS %in% 0:3)) {
        return("SS_outside_allowed_codes")
      }
      if (!all(d$SS %in% 1:3)) {
        return(NULL)
      }
      if (all(!d$EVID %in% c(1, 4))) {
        return("SS_on_non_dose")
      }
      if (all(c("AMT", "II") %in% names(d)) && all(d$EVID %in% c(1, 4)) &&
            isTRUE(all(d$AMT > 0 & (!is.finite(d$II) | d$II <= 0)))) {
        return("SS_requires_positive_II")
      }
    }
    return(NULL)
  }
  if (id == "CORE-DOSE-006") {
    labels <- c(
      "AMT / RATE differs from DUR" = "AMT_RATE_DUR_mismatch",
      "negative RATE other than -1 or -2" = "invalid_negative_RATE",
      "RATE on a non-dose record" = "RATE_on_non_dose",
      "RATE = -2 without DUR" = "modeled_duration_missing_DUR"
    )
    issue <- unique(d[["issue"]])
  } else if (id == "CORE-STRUCT-005") {
    if (identical(unique(d[["review_priority"]]), "Medium")) {
      return("auxiliary_grid_duplicates")
    }
    labels <- c(
      "exact duplicate row" = "exact_duplicate_rows",
      "same key, different values" = "same_key_different_values"
    )
    issue <- unique(d[["duplicate_type"]])
  } else {
    return(NULL)
  }
  if (length(issue) == 1L && issue %in% names(labels)) {
    labels[[as.character(issue)]]
  }
}

#' Build the summary or bounded numeric evidence a provider may receive
#'
#' `r lifecycle::badge("experimental")`
#'
#' @param findings Original output of [pmxdchk::run_nmpk_checks()].
#' @param check_id One flagged check ID.
#' @param scope `"summary"` (L1), `"flagged"` (L2, first ten affected
#'   rows without times), or `"subject"` (L3, up to fifteen local rows around
#'   the first affected row or from the start for subject-level flags).
#' @param subject For L3 only, a character ID affected by this check. It is
#'   used locally for selection, never as a field in the request.
#' @return A [pmxdchk::review_evidence()] list, optionally extended with a
#'   fixed observed reason code for unambiguous SS, infusion or duplicate
#'   flags, bounded numeric records, truncation indicator and time basis.
#'   L3 times are shifted to a common relative origin. No raw rows, absolute
#'   row indices, IDs or free text are included. Numeric patterns can still
#'   be sensitive or identifying. This function performs no network activity.
#' @export
#' @examples
#' f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
#' build_ai_evidence(f, "CORE-DOSE-001")
#' build_ai_evidence(f, "CORE-DOSE-001", scope = "flagged")
build_ai_evidence <- function(findings, check_id, scope = "summary",
                              subject = NULL) {
  check_scope(scope, "subject")
  if (scope != "subject" && !is.null(subject)) {
    stop("Only subject scope accepts a subject selection.")
  }
  e <- pmxdchk::review_evidence(findings, check_id)
  e$observed_rule_branch <- observed_branch(findings, check_id)
  if (scope == "summary") {
    return(e)
  }
  e$scope <- scope
  e$version <- 2L
  c(e, local_records(findings, check_id, scope, subject))
}
