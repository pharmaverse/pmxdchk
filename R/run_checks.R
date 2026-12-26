#' The thresholds of the checks
#'
#' Every cutoff a check compares against is declared here, with its default
#' and the text the app shows for it. `default_thresholds()` and the settings
#' of the app are built from this list.
#'
#' @return A list with one element per threshold: `name`, `default`, `label`,
#'   `help`, `min` (the smallest value accepted), `step` of the input,
#'   `percent` (whether the app shows the fraction as a percentage), and
#'   `advanced` (whether the app shows it only on request).
#' @noRd
threshold_specs <- function() {
  spec <- function(name, default, label, help, min = 0, step = 1,
                   percent = FALSE, advanced = FALSE) {
    list(
      name = name, default = default, label = label, help = help, min = min,
      step = step, percent = percent, advanced = advanced
    )
  }
  list(
    spec(
      "outlier_nmad", 5, "Outlier cutoff (robust |z|)",
      paste(
        "Distance from the median, in robust standard deviations (MAD), beyond",
        "which a concentration, dose, or sampling-time deviation is flagged.",
        "Higher means fewer flags."
      ),
      min = 1, step = 0.5
    ),
    spec(
      "outlier_iqr_k", 3, "Covariate boxplot fence (x IQR)",
      paste(
        "Covariate values further than this many interquartile ranges from",
        "the quartiles are flagged. 1.5 is the usual boxplot whisker; 3 flags",
        "only far outliers."
      ),
      min = 0.5, step = 0.5
    ),
    spec(
      "min_quantifiable_n", 2, "Min quantifiable records",
      paste(
        "Minimum quantifiable PK observations required per subject or",
        "occasion (CORE-OBS-006)."
      ),
      min = 1
    ),
    spec(
      "predose_cmax_frac", 0.05, "Predose cutoff (% of Cmax)",
      paste(
        "A quantifiable predose concentration above this percentage of the",
        "subject's Cmax is flagged (CORE-OBS-004)."
      ),
      percent = TRUE
    ),
    spec(
      "outlier_min_n", 5, "Min values to assess outliers",
      paste(
        "Concentration and covariate outliers are assessed only among at",
        "least this many values. Cross-study DV/AMT comparisons require",
        "this many subjects per study and time group."
      ),
      min = 3, advanced = TRUE
    ),
    spec(
      "cov_change_frac", 0.5, "Covariate change cutoff (%)",
      paste(
        "A time-varying covariate changing by more than this percentage",
        "between consecutive records of a subject is flagged (CORE-COV-006)."
      ),
      step = 5, percent = TRUE, advanced = TRUE
    ),
    spec(
      "rate_dur_tolerance", 0.05, "AMT / RATE against DUR (%)",
      paste(
        "AMT / RATE differing from DUR by more than this percentage is",
        "flagged (CORE-DOSE-006)."
      ),
      percent = TRUE, advanced = TRUE
    ),
    spec(
      "study_median_fold", 2, "Cross-study median ratio",
      paste(
        "Flags a ratio above this factor for covariate or dose-normalized",
        "concentration medians across studies (CORE-INT-003)."
      ),
      min = 1, step = 0.5, advanced = TRUE
    ),
    spec(
      "analyte_magnitude_fold", 1000, "Analyte magnitude ratio",
      paste(
        "Median concentrations of two analytes differing by more than this",
        "factor are flagged (CORE-CMP-003)."
      ),
      min = 1, step = 100, advanced = TRUE
    ),
    spec(
      "tad_tolerance", 0.01, "TAD tolerance (TIME units)",
      "Maximum absolute difference from elapsed time since the dose start.",
      step = 0.01, advanced = TRUE
    ),
    spec(
      "review_nmad", 0, "Additional concentration review (MAD)",
      paste(
        "0 disables extra review. Set a lower cutoff, for example 3, to",
        "review concentrations up to the primary cutoff without repeats."
      ),
      step = 0.5, advanced = TRUE
    )
  )
}

#' Default check thresholds
#'
#' Conservative defaults for every cutoff the checks compare against. Passed
#' into every check by [run_nmpk_checks()]; override individual elements to
#' retune without touching check code.
#'
#' @return A named list of thresholds:
#'   `outlier_nmad`, the robust cutoff for concentration, dose, and
#'   sampling-time outliers; `tad_tolerance`, the absolute tolerance for
#'   supplied versus reconstructed TAD in TIME units; `review_nmad`,
#'   the optional lower concentration review cutoff (0 disables it);
#'   `outlier_iqr_k`, the boxplot fence multiplier for
#'   covariate outliers; `min_quantifiable_n`, the minimum number of
#'   quantifiable records per subject; `predose_cmax_frac`, the predose cutoff
#'   as a fraction of Cmax; `outlier_min_n`, the smallest group in which
#'   outliers are assessed; `cov_change_frac`, the relative change of a
#'   time-varying covariate between two records; `rate_dur_tolerance`, the
#'   relative difference allowed between `AMT / RATE` and `DUR`;
#'   `study_median_fold`, the ratio of study medians for covariates or
#'   dose-normalized concentrations (at least `outlier_min_n` subjects
#'   per study in each concentration group); and
#'   `analyte_magnitude_fold`, the ratio of median concentrations between
#'   analytes.
#' @export
#' @examples
#' th <- default_thresholds()
#' th$min_quantifiable_n <- 3
default_thresholds <- function() {
  specs <- threshold_specs()
  stats::setNames(
    lapply(specs, function(s) s$default),
    vapply(specs, function(s) s$name, character(1))
  )
}

#' The smallest value accepted for each threshold
#'
#' @return A named numeric vector.
#' @noRd
threshold_minimums <- function() {
  specs <- threshold_specs()
  stats::setNames(
    vapply(specs, function(s) s$min, numeric(1)),
    vapply(specs, function(s) s$name, character(1))
  )
}

#' Thresholds that are not a single number at or above their minimum
#'
#' @param thresholds A named list of thresholds, each named in
#'   `threshold_specs()`.
#' @return The names of the invalid elements.
#' @noRd
invalid_thresholds <- function(thresholds) {
  minimums <- threshold_minimums()
  ok <- vapply(names(thresholds), function(name) {
    x <- thresholds[[name]]
    is.numeric(x) && length(x) == 1 && is.finite(x) && x >= minimums[[name]]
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
      "Threshold(s) must be a single number at or above the minimum: ",
      paste0(
        bad, " (at least ", threshold_minimums()[bad], ")",
        collapse = ", "
      ),
      "."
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
#' @param data A NONMEM-style (NMPK) data frame. With zero rows, all checks
#'   and summaries are skipped.
#' @param dataset Optional name of the dataset, shown in reports and exports.
#'   By default the name of the object passed as `data`.
#' @param pk_ytype Optional single `YTYPE` value for a mixed PK/PD table.
#'   Keeps that observation type and all non-observation rows. With no
#'   `EVID`, events can be derived only when positive amounts and observed
#'   DVs are mutually exclusive and the opposite field is missing. A mixed
#'   `YTYPE` table needs an explicit selection for that derivation.
#' @param dv_scale Scale of observed DV: `"linear"` (unchanged), `"log"`
#'   (natural log), or `"log10"`. Only uncensored observations with MDV 0
#'   are back-transformed. Supply LLOQ on the linear scale. The original
#'   data and original row numbers are retained.
#' @param mapping Named character vector mapping canonical variable names to
#'   the columns that hold them (`c(ID = "USUBJID", TIME = "TAFD")`). When
#'   `NULL`, the mapping is guessed with [guess_mapping()], which keeps the
#'   columns that already use canonical names; pass `character()` to use the
#'   column names exactly as they are. A column that already carries a
#'   canonical name given to another column is kept as `<name>_original`.
#' @param covariates Optional list naming the covariates of the dataset, by
#'   canonical or column name: `continuous`, `categorical`, and
#'   `time_varying` (the continuous ones that change within a subject by
#'   design). When `NULL`, they are guessed with [guess_covariates()].
#' @param thresholds A named list of thresholds; see [default_thresholds()].
#'   Elements not supplied fall back to their defaults. Each must be a single
#'   number of at least 0; at least 1 for `outlier_nmad`,
#'   `min_quantifiable_n`, `study_median_fold`, and `analyte_magnitude_fold`,
#'   0.5 for `outlier_iqr_k`, and 3 for `outlier_min_n`.
#'
#' @return A tibble with one row per check or summary: `check_id`, `title`,
#'   `domain`, `kind` (`"check"`, or `"summary"` for an entry that describes
#'   the dataset and never flags), `severity`, `status`, `n_flagged`, `unit`
#'   (what `n_flagged` counts, for example `"record"` or `"subject"`), and
#'   `message`. The findings carry what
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
                            dataset = NULL, covariates = NULL,
                            pk_ytype = NULL, dv_scale = "linear") {
  thresholds <- resolve_thresholds(thresholds)
  if (is.null(dataset) && is.name(substitute(data))) {
    dataset <- deparse(substitute(data))
  }
  dataset <- prepare_dataset(
    data, mapping, dataset, covariates,
    pk_ytype = pk_ytype, dv_scale = dv_scale
  )
  specs <- order_checks(check_registry())
  # Summaries describe the dataset; they run last and may read the results.
  is_summary <- vapply(specs, function(s) s$kind == "summary", logical(1))
  specs <- c(specs[!is_summary], specs[is_summary])

  results <- list()
  for (spec in specs) {
    results[[spec$id]] <- run_one_check(spec, dataset, results, thresholds)
  }

  findings <- results_to_tibble(results)
  inferred <- results[["CORE-STUDYTYPE-001"]]$summary_table
  attr(findings, "study_type") <- as.character(
    inferred$study_type[inferred$applicable]
  )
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
#' @param ignore Canonical names that the dataset uses for a column that must
#'   not be read as that variable; the column is kept as `<name>_original`.
#' @return A tibble with canonical column names where mapped.
#' @importFrom stats setNames
#' @noRd
apply_mapping <- function(data, mapping = NULL, ignore = character()) {
  data <- tibble::as_tibble(data)
  ignore <- setdiff(intersect(ignore, names(data)), c(mapping, names(mapping)))
  names(data)[match(ignore, names(data))] <- paste0(ignore, "_original")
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
  if (!nrow(data)) {
    return(finalize_result(spec, result_skip("The dataset has no data rows.")))
  }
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
  if ("TIME" %in% spec$min_vars && !any(is.finite(data$TIME))) {
    return(finalize_result(spec, result_skip("No usable TIME values.")))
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
  finalize_result(spec, partial, data)
}

#' Attach registry metadata to a partial result
#'
#' Besides the metadata, this derives what the consumers of a result would
#' otherwise have to guess: the subjects it is about, and the columns the
#' check added to its flagged records.
#'
#' @param spec A registry entry.
#' @param partial A partial result from a check function or helper.
#' @param data The prepared data the check ran on, when it ran.
#' @return A `new_check_result()` object.
#' @importFrom rlang %||%
#' @noRd
finalize_result <- function(spec, partial, data = NULL) {
  records <- partial$flagged_records
  ids <- c(
    as.character(records[["ID"]]),
    as.character(partial$subject_list[["ID"]]),
    as.character(partial$summary_table[["ID"]])
  )
  status <- partial$status
  if (spec$kind == "summary" && status == "pass") {
    status <- "info"
  }
  new_check_result(
    check_id = spec$id,
    title = spec$title,
    domain = spec$domain,
    kind = spec$kind,
    severity = partial$severity %||% spec$severity,
    status = status,
    message = partial$message,
    n_flagged = partial$n_flagged %||% 0L,
    unit = spec$unit,
    summary_table = partial$summary_table,
    flagged_records = partial$flagged_records,
    subject_list = partial$subject_list,
    subjects = unique(ids[!is.na(ids)]),
    detail_columns = as.character(setdiff(names(records), names(data))),
    profile = spec$profile,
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
      kind = character(), severity = character(),
      status = character(), n_flagged = integer(), unit = character(),
      message = character()
    ))
  }
  purrr::map_dfr(results, function(r) {
    tibble::tibble(
      check_id = r$check_id,
      title = r$title,
      domain = r$domain,
      kind = r$kind,
      severity = r$severity,
      status = r$status,
      n_flagged = r$n_flagged,
      unit = r$unit,
      message = r$message
    )
  })
}
