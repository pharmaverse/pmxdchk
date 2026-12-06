#' CORE-OCC-001: Occasion and period internal consistency
#'
#' When an occasion / dose-number / period variable is present, flags records
#' where the occasion number decreases as TIME increases within a subject. In
#' a subject whose TIME starts again at a new occasion, records cannot be
#' ordered by time: the records that restart the clock are flagged instead,
#' unless they are reset records (EVID 3 or 4).
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_occ_consistency <- function(data, thresholds) {
  occ_col <- intersect(c("OCC", "DOSNO", "PERIOD"), names(data))[1]
  if (is.na(occ_col)) {
    return(result_skip("No occasion/dose-number/period variable present."))
  }
  time <- data$TIME
  occ <- suppressWarnings(as.numeric(data[[occ_col]]))
  reset <- if ("EVID" %in% names(data)) {
    data$EVID %in% c(3, 4)
  } else {
    rep(FALSE, nrow(data))
  }

  restart <- integer(0)
  flagged <- integer(0)
  for (idx in split(seq_len(nrow(data)), data$ID)) {
    back <- c(FALSE, diff(time[idx]) < 0 & diff(occ[idx]) != 0) %in% TRUE
    if (any(back)) {
      restart <- c(restart, idx[back & !reset[idx]])
      next
    }
    o <- idx[order(time[idx])]
    dec <- c(FALSE, diff(occ[o]) < 0)
    dec[is.na(dec)] <- FALSE
    flagged <- c(flagged, o[dec])
  }

  if (length(c(restart, flagged)) == 0) {
    return(result_pass(paste0(
      occ_col, " is non-decreasing with time within each subject."
    )))
  }
  found <- c(
    if (length(restart) > 0) {
      paste0(
        length(restart), " record(s) where TIME starts again at a new ",
        occ_col, " without a reset record (EVID 3 or 4)"
      )
    },
    if (length(flagged) > 0) {
      paste0(
        length(flagged), " record(s) where ", occ_col,
        " decreases as time increases"
      )
    }
  )
  flagged <- sort(c(restart, flagged))
  result_flag(
    message = paste0(paste(found, collapse = "; "), "."),
    n_flagged = length(flagged),
    flagged_records = tibble::as_tibble(data[flagged, , drop = FALSE])
  )
}

#' Register the occasion checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_occasion_checks <- function() {
  register_check(
    id = "CORE-OCC-001",
    fn = check_occ_consistency,
    title = "Occasion and Period Internal Consistency",
    domain = "occasion",
    severity = "High",
    min_vars = c("ID", "TIME"),
    requires = "CORE-TIME-001",
    rule = paste0(
      "Orders each subject's records by TIME and flags a record whose ",
      "occasion (OCC, DOSNO, or PERIOD) is lower than the record before ",
      "it. This also detects overlapping occasion time ranges. Where ",
      "TIME starts again at a new occasion, the record that restarts the ",
      "clock is flagged instead, unless it is a reset record (EVID 3 or ",
      "4): NONMEM stops at a TIME lower than that of the record before."
    ),
    guidance = paste0(
      "Correct the occasion assignment or the time of the flagged ",
      "records. Where the clock restarts, begin the occasion with a reset ",
      "record or give TIME on one continuous scale."
    )
  )

  invisible(NULL)
}
