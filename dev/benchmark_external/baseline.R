# Keep counts and rule metadata, not the subject-level evidence.
rule_rows <- function(f, study, mode) {
  x <- f[f$kind == "check", ]
  results <- attr(f, "results")[x$check_id]
  data.frame(
    study = study, mode = mode, check_id = x$check_id, title = x$title,
    severity = x$severity, status = x$status, flagged = x$n_flagged,
    unit = x$unit,
    subjects = vapply(results, function(r) {
      if (r$status == "flag") length(r$subjects) else 0L
    }, integer(1)),
    skip_reason = ifelse(x$status == "skip", x$message, ""),
    row.names = NULL
  )
}

baseline_counts <- function(f, study, mode) {
  x <- f[f$kind == "check", ]
  ds <- attr(f, "dataset")
  core <- c("ID", "TIME", "EVID", "MDV", "DV", "AMT")
  missing <- setdiff(core, setdiff(names(ds$data), ds$derived))
  flags <- attr(f, "results")[flag_ids(f)]
  data.frame(
    study = study, mode = mode, rows = nrow(ds$data),
    subjects = length(unique(ds$data$ID)),
    missing_core = paste(missing, collapse = ";"),
    study_type = paste(setdiff(attr(f, "study_type"), "All"), collapse = ";"),
    pass = sum(x$status == "pass"), flag = sum(x$status == "flag"),
    skip = sum(x$status == "skip"), error = sum(x$status == "error"),
    subjects_linked = length(unique(unlist(lapply(flags, "[[", "subjects")))),
    unlinked_flags = sum(vapply(flags, function(r) length(r$subjects) == 0, logical(1)))
  )
}

score_inputs <- function(raw, pk) {
  summaries <- details <- list()
  for (study in names(pk)) {
    for (mode in c("as_read", "pk_events")) {
      x <- if (mode == "as_read") raw[[study]] else pk[[study]]
      f <- pmxdchk::run_nmpk_checks(x)
      key <- paste(study, mode)
      summaries[[key]] <- baseline_counts(f, study, mode)
      details[[key]] <- rule_rows(f, study, mode)
    }
  }
  list(
    baseline = dplyr::bind_rows(summaries),
    rules = dplyr::bind_rows(details)
  )
}
