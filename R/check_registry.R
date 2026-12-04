#' Register a check in the package registry
#'
#' Each entry holds the function implementing the check, its minimum
#' variables, severity, and prerequisite check IDs (the dependency graph the
#' runner sorts on). A check decides from the data whether it applies and
#' skips itself otherwise.
#'
#' @param id Character scalar, the check identifier.
#' @param fn The check function, with signature `function(data, thresholds)`
#'   returning a partial result (see `result_pass()`).
#' @param title Human-readable check title.
#' @param domain Check domain (e.g. `"structure"`).
#' @param severity One of `"Critical"`, `"High"`, `"Medium"`.
#' @param kind `"check"`, or `"summary"` for an entry that describes the
#'   dataset and never flags. A summary runs after the checks and its result
#'   has the status `"info"`.
#' @param profile Whether the concentration-time profile of a subject helps
#'   to review the finding.
#' @param unit What the check counts in `n_flagged`, in the singular.
#' @param min_vars Character vector of canonical variables required; the
#'   check is skipped if any is absent. Use `character()` to always run.
#' @param requires Character vector of prerequisite check IDs.
#' @param rule Plain-language statement of what is flagged, including any
#'   cutoff, shown to the reviewer next to each finding.
#' @param guidance What the reviewer should do when the check flags.
#'
#' @return Invisibly, the registered entry.
#' @noRd
register_check <- function(id, fn, title, domain, severity,
                           kind = "check", profile = TRUE,
                           unit = "record",
                           min_vars = character(),
                           requires = character(),
                           rule = "", guidance = "") {
  the$registry[[id]] <- list(
    id = id,
    fn = fn,
    title = title,
    domain = domain,
    severity = severity,
    kind = kind,
    profile = profile,
    unit = unit,
    min_vars = min_vars,
    requires = requires,
    rule = rule,
    guidance = guidance
  )
  invisible(the$registry[[id]])
}

#' Access the check registry
#'
#' @return A named list of registered check entries.
#' @noRd
check_registry <- function() {
  the$registry
}

#' Register all built-in Public Core checks
#'
#' Called from `.onLoad()`. Each `checks_<domain>.R` file registers the checks
#' it implements, next to their code; a new domain is added to this list.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_builtin_checks <- function() {
  the$registry <- list()
  register_studytype_checks()
  register_structure_checks()
  register_time_checks()
  register_dosing_checks()
  register_observations_checks()
  register_covariates_checks()
  register_compartment_checks()
  register_occasion_checks()
  register_integrated_checks()
  register_readiness_checks()
  invisible(NULL)
}

#' Catalogue of available checks
#'
#' Lists every check the package runs, with the rule it applies and what to do
#' when it flags, and the summaries that describe the dataset without
#' flagging anything.
#'
#' @return A tibble with one row per entry: `check_id`, `title`, `domain`,
#'   `kind` (`"check"` or `"summary"`), `severity`, `needs` (the variables
#'   without which the entry is skipped), `rule`, `guidance`.
#' @export
#' @examples
#' check_catalogue()
check_catalogue <- function() {
  purrr::map_dfr(check_registry(), function(spec) {
    tibble::tibble(
      check_id = spec$id,
      title = spec$title,
      domain = spec$domain,
      kind = spec$kind,
      severity = spec$severity,
      needs = paste(spec$min_vars, collapse = ", "),
      rule = spec$rule,
      guidance = spec$guidance
    )
  })
}
