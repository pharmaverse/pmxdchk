#' Construct a standardized check result
#'
#' Internal constructor for the object every check returns once finalized by the
#' runner. The UI, the exports, and the report consume only this structure and
#' do not have to guess at its contents: the subjects, the columns a check added
#' to its records, and whether a profile helps are stated.
#'
#' @param check_id Character scalar, the check identifier
#'   (e.g. `"CORE-STRUCT-001"`).
#' @param title Character scalar, human-readable check title.
#' @param domain Character scalar, the check domain (e.g. `"structure"`).
#' @param kind `"check"` or `"summary"`.
#' @param severity One of `"Critical"`, `"High"`, `"Medium"`.
#' @param status One of `"pass"`, `"flag"`, `"skip"`, `"error"`, or `"info"`
#'   for a summary, which describes the dataset and never flags.
#' @param message Character scalar, one-line human-readable conclusion.
#' @param n_flagged Integer, number of flagged items.
#' @param unit Character scalar, what `n_flagged` counts (e.g. `"record"`).
#' @param summary_table,flagged_records,subject_list Optional tibbles carrying
#'   the check's structured output. `flagged_records` are rows of the checked
#'   dataset, with their `.rowid`, plus the columns named in `detail_columns`.
#' @param subjects Character vector of the subjects the result is about.
#' @param detail_columns Names of the columns of `flagged_records` that the
#'   check added to explain the flag (for example `issue`).
#' @param profile Whether the concentration-time profile of a subject helps
#'   to review the finding.
#' @param rule,guidance Character scalars from the registry: what the check
#'   flags and what to do about it.
#'
#' @return An object of class `pmxdchk_check_result`.
#' @noRd
new_check_result <- function(check_id, title, domain, severity, status, message,
                             kind = "check",
                             n_flagged = 0L, unit = "record",
                             summary_table = NULL,
                             flagged_records = NULL,
                             subject_list = NULL,
                             subjects = character(),
                             detail_columns = character(),
                             profile = FALSE,
                             rule = "", guidance = "") {
  stopifnot(
    rlang::is_string(check_id),
    rlang::is_string(status),
    status %in% c("pass", "flag", "skip", "error", "info"),
    severity %in% c("Critical", "High", "Medium")
  )
  structure(
    list(
      check_id = check_id,
      title = title,
      domain = domain,
      kind = kind,
      severity = severity,
      status = status,
      message = message,
      n_flagged = as.integer(n_flagged),
      unit = unit,
      summary_table = summary_table,
      flagged_records = flagged_records,
      subject_list = subject_list,
      subjects = subjects,
      detail_columns = detail_columns,
      profile = profile,
      rule = rule,
      guidance = guidance
    ),
    class = "pmxdchk_check_result"
  )
}

#' Partial result helpers for check functions
#'
#' Check functions return the *logic* of a result (status, message, outputs)
#' without repeating metadata; the runner attaches the rest from the registry
#' and derives the subjects and the detail columns. These helpers build that
#' partial list.
#'
#' @param message One-line conclusion.
#' @param n_flagged Number of flagged items, in the unit the registry states.
#' @param summary_table,flagged_records,subject_list Optional output tibbles.
#'
#' @return A list consumed by `finalize_result()`.
#' @noRd
result_pass <- function(message, summary_table = NULL, subject_list = NULL) {
  list(
    status = "pass", message = message, n_flagged = 0L,
    summary_table = summary_table, subject_list = subject_list
  )
}

#' @noRd
result_flag <- function(message, n_flagged, flagged_records = NULL,
                        summary_table = NULL, subject_list = NULL) {
  list(
    status = "flag", message = message, n_flagged = as.integer(n_flagged),
    flagged_records = flagged_records, summary_table = summary_table,
    subject_list = subject_list
  )
}

#' @noRd
result_skip <- function(message) {
  list(status = "skip", message = message, n_flagged = 0L)
}
