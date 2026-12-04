#' Default check thresholds
#'
#' Conservative, data-driven defaults for checks that take tunable cutoffs.
#' Passed into every check by [run_nmpk_checks()]; override individual elements
#' to retune without touching check code.
#'
#' @return A named list of thresholds.
#' @export
#' @examples
#' th <- default_thresholds()
#' th$min_quantifiable_n <- 3
default_thresholds <- function() {
  list(
    outlier_nmad = 5,        # robust (MAD-based) cutoff for continuous outliers
    outlier_iqr_k = 3,       # boxplot fence multiplier for covariate outliers
    min_quantifiable_n = 2,  # minimum quantifiable PK records per subject
    predose_cmax_frac = 0.05 # predose cutoff as a fraction of Cmax
  )
}

#' Thresholds that are not a single non-negative number
#'
#' @param thresholds A named list of thresholds.
#' @return The names of the invalid elements.
#' @noRd
invalid_thresholds <- function(thresholds) {
  ok <- vapply(thresholds, function(x) {
    is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 0
  }, logical(1))
  names(thresholds)[!ok]
}

#' Fill in default thresholds and validate the result
#'
#' @param thresholds A named list overriding elements of
#'   [default_thresholds()].
#' @return The complete thresholds list.
#' @noRd
resolve_thresholds <- function(thresholds) {
  defaults <- default_thresholds()
  if (length(thresholds) > 0 && !rlang::is_named(thresholds)) {
    rlang::abort("`thresholds` must be a named list.")
  }
  unknown <- setdiff(names(thresholds), names(defaults))
  if (length(unknown) > 0) {
    rlang::abort(paste0(
      "Unknown threshold(s): ", paste(unknown, collapse = ", "),
      ". See `default_thresholds()`."
    ))
  }
  defaults[names(thresholds)] <- thresholds
  bad <- invalid_thresholds(defaults)
  if (length(bad) > 0) {
    rlang::abort(paste0(
      "Threshold(s) must be a single non-negative number: ",
      paste(bad, collapse = ", "), "."
    ))
  }
  defaults
}

#' Run NONMEM dataset quality checks
#'
#' Headless entry point and the same path the Shiny app uses. Applies the
#' variable mapping, orders checks by their prerequisites, evaluates skip
#' conditions, runs each check, and returns a tidy findings tibble. Every
#' check is run on every dataset; a check that does not apply, for example an
#' infusion check on a dataset without `RATE`, reports that it was skipped.
#'
#' @param data A data frame of a NONMEM-style (NMPK) dataset.
#' @param dataset Optional name of the dataset, shown in reports and exports.
#'   By default the name of the object passed as `data`.
#' @param mapping Optional named character vector mapping canonical variable
#'   names to user column names (`c(ID = "USUBJID", TIME = "TAFD")`). When
#'   `NULL`, columns are assumed to already use canonical names. A column that
#'   already carries a canonical name given to another column is kept as
#'   `<name>_original`.
#' @param thresholds A named list of thresholds; see [default_thresholds()].
#'   Elements not supplied fall back to their defaults. Each must be a single
#'   non-negative number.
#'
#' @return A tibble with one row per check: `check_id`, `title`, `domain`,
#'   `severity`, `status`, `n_flagged`, `unit` (what `n_flagged` counts, for
#'   example `"record"` or `"subject"`), `message`. The findings carry what
#'   is needed to report on them, as attributes: `"results"`, the full result
#'   of each check (its flagged records, subject list, and summary table) in
#'   a list named by check ID; `"dataset"`, the dataset as it was checked
#'   (`data`), as it was given (`raw`), its `mapping`, and its `name`;
#'   `"thresholds"`; `"run_time"`; and `"study_type"`, the study types
#'   inferred by [infer_study_type()]. [write_check_report()] turns the
#'   findings into a report.
#' @export
#' @examples
#' df <- data.frame(
#'   ID = c(1, 1), TIME = c(0, 1), EVID = c(1, 0),
#'   MDV = c(1, 0), DV = c(0, 5), AMT = c(100, 0)
#' )
#' run_nmpk_checks(df)
run_nmpk_checks <- function(data, mapping = NULL,
                            thresholds = default_thresholds(),
                            dataset = NULL) {
  thresholds <- resolve_thresholds(thresholds)
  if (is.null(dataset) && is.name(substitute(data))) {
    dataset <- deparse(substitute(data))
  }
  dataset <- prepare_dataset(data, mapping, dataset)
  specs <- order_checks(check_registry())

  results <- list()
  for (spec in specs) {
    results[[spec$id]] <- run_one_check(spec, dataset, results, thresholds)
  }

  findings <- results_to_tibble(results)
  inferred <- results[["CORE-STUDYTYPE-001"]]$summary_table
  attr(findings, "study_type") <- inferred$study_type[inferred$applicable]
  attr(findings, "dataset") <- dataset
  attr(findings, "thresholds") <- thresholds
  attr(findings, "run_time") <- Sys.time()
  attr(findings, "results") <- results
  findings
}

#' Apply a variable mapping to a dataset
#'
#' Renames user columns to canonical names. A column that already carries a
#' canonical name given to another column is kept as `<name>_original`.
#'
#' @inheritParams run_nmpk_checks
#' @return A tibble with canonical column names where mapped.
#' @importFrom stats setNames
#' @noRd
apply_mapping <- function(data, mapping = NULL) {
  data <- tibble::as_tibble(data)
  if (is.null(mapping) || length(mapping) == 0) {
    return(data)
  }
  present <- mapping[mapping %in% names(data)]
  if (length(present) == 0) {
    return(data)
  }
  displaced <- setdiff(intersect(names(present), names(data)), present)
  names(data)[match(displaced, names(data))] <- paste0(displaced, "_original")
  dplyr::rename(data, !!!stats::setNames(unname(present), names(present)))
}

#' Order checks so prerequisites run first
#'
#' Stable topological sort on the `requires` edges. Prerequisites that are not
#' registered (e.g. checks from a later phase) are ignored.
#'
#' @param registry The check registry.
#' @return The registry as an ordered list.
#' @noRd
order_checks <- function(registry) {
  ids <- names(registry)
  visit <- function(id, ordered) {
    if (id %in% ordered) {
      return(ordered)
    }
    for (dep in intersect(registry[[id]]$requires, ids)) {
      ordered <- visit(dep, ordered)
    }
    c(ordered, id)
  }
  ordered <- character()
  for (id in ids) ordered <- visit(id, ordered)
  registry[ordered]
}

#' Run a single check, handling skip and error states
#'
#' @param spec A registry entry.
#' @param dataset The prepared dataset, see `prepare_dataset()`.
#' @param results Results accumulated so far (for prerequisite evaluation).
#' @param thresholds The thresholds list.
#' @return A `new_check_result()` object.
#' @noRd
run_one_check <- function(spec, dataset, results, thresholds) {
  data <- dataset$data
  blocked <- intersect(spec$requires, names(results))
  blocked <- blocked[vapply(
    results[blocked], function(r) r$status %in% c("skip", "error"), logical(1)
  )]
  if (length(blocked) > 0) {
    return(finalize_result(spec, result_skip(paste0(
      "Skipped: prerequisite check(s) not satisfied (",
      paste(blocked, collapse = ", "), ")."
    ))))
  }

  missing_vars <- setdiff(spec$min_vars, names(data))
  if (length(missing_vars) > 0) {
    return(finalize_result(spec, result_skip(paste0(
      "Skipped: required variable(s) absent (",
      paste(missing_vars, collapse = ", "), ")."
    ))))
  }

  args <- list(data, thresholds)
  if ("results" %in% names(formals(spec$fn))) {
    args$results <- results
  }
  if ("dataset" %in% names(formals(spec$fn))) {
    args$dataset <- dataset
  }
  partial <- tryCatch(
    do.call(spec$fn, args),
    error = function(e) {
      list(status = "error", message = conditionMessage(e), n_flagged = 0L)
    }
  )
  finalize_result(spec, partial)
}

#' Attach registry metadata to a partial result
#'
#' @param spec A registry entry.
#' @param partial A partial result from a check function or helper.
#' @return A `new_check_result()` object.
#' @importFrom rlang %||%
#' @noRd
finalize_result <- function(spec, partial) {
  new_check_result(
    check_id = spec$id,
    title = spec$title,
    domain = spec$domain,
    severity = spec$severity,
    status = partial$status,
    message = partial$message,
    n_flagged = partial$n_flagged %||% 0L,
    unit = spec$unit,
    summary_table = partial$summary_table,
    flagged_records = partial$flagged_records,
    subject_list = partial$subject_list,
    plot_data = partial$plot_data,
    rule = spec$rule,
    guidance = spec$guidance
  )
}

#' Flatten check results into a tidy findings tibble
#'
#' @param results A list of `new_check_result()` objects.
#' @return One row per check.
#' @noRd
results_to_tibble <- function(results) {
  if (length(results) == 0) {
    return(tibble::tibble(
      check_id = character(), title = character(), domain = character(),
      severity = character(),
      status = character(), n_flagged = integer(), unit = character(),
      message = character()
    ))
  }
  purrr::map_dfr(results, function(r) {
    tibble::tibble(
      check_id = r$check_id,
      title = r$title,
      domain = r$domain,
      severity = r$severity,
      status = r$status,
      n_flagged = r$n_flagged,
      unit = r$unit,
      message = r$message
    )
  })
}
