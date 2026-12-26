#' Variables that the checks read as numbers
#'
#' @return A character vector of canonical variable names.
#' @noRd
numeric_variables <- function() {
  c(
    "TIME", "NTIME", "EVID", "MDV", "DV", "AMT", "RATE", "DUR", "II", "ADDL",
    "SS"
  )
}

#' A vector as numbers
#'
#' @param x A vector.
#' @return A numeric vector; values that do not parse become `NA`.
#' @noRd
to_number <- function(x) {
  if (is.numeric(x)) {
    return(x)
  }
  suppressWarnings(as.numeric(as.character(x)))
}

#' Number of values that do not parse as numbers
#'
#' @param x A vector.
#' @return An integer scalar; missing and blank values are not counted.
#' @noRd
n_unparsable <- function(x) {
  if (is.numeric(x)) {
    return(0L)
  }
  text <- as.character(x)
  text <- text[!is.na(text) & trimws(text) != ""]
  sum(is.na(suppressWarnings(as.numeric(text))))
}

#' Prepare a dataset for checking
#'
#' Done once, before any check, plot, or export: the variable mapping is
#' applied, the variables in `numeric_variables()` are converted to numbers,
#' a missing `MDV` is taken from `EVID` (0 on observation records, 1 on all
#' others), every record gets its row number in `.rowid`, and the covariates
#' are settled. Checks, plots, and exports all work from the result.
#'
#' @param data A data frame, or a dataset that is already prepared.
#' @param mapping Named character vector mapping canonical variable names to
#'   column names; `NULL` to guess it, `character()` for none.
#' @param name Optional name of the dataset, for reports and exports.
#' @param covariates Optional list with `continuous`, `categorical`, and
#'   `time_varying` covariate names; `NULL` to guess them.
#' @param ignore Canonical names used by columns that must not be read as
#'   that variable, see `apply_mapping()`.
#' @return A `pmxdchk_dataset`: a list with `data` (the prepared tibble), `raw`
#'   (the dataset as it was given), `mapping`, `covariates`, `name`,
#'   `unparsable` (a named integer vector: per variable expected to be
#'   numeric, the number of values that are not), and `derived` (the names of
#'   the variables that were not in the dataset and were worked out).
#' @noRd
prepare_dataset <- function(data, mapping = NULL, name = NULL,
                            covariates = NULL, ignore = character()) {
  if (inherits(data, "pmxdchk_dataset")) {
    return(data)
  }
  raw <- tibble::as_tibble(data)
  if (is.null(mapping)) {
    mapping <- guess_mapping(names(raw))
  }
  prepared <- apply_mapping(raw, mapping, ignore)
  expected <- intersect(
    c("ID", numeric_variables(), "CMT", "DVID"), names(prepared)
  )
  unparsable <- vapply(prepared[expected], n_unparsable, integer(1))
  for (variable in intersect(numeric_variables(), names(prepared))) {
    prepared[[variable]] <- to_number(prepared[[variable]])
  }
  derived <- character()
  if (!"MDV" %in% names(prepared) && "EVID" %in% names(prepared)) {
    prepared$MDV <- as.numeric(!is_obs(prepared$EVID))
    derived <- "MDV"
  }
  prepared[[".rowid"]] <- seq_len(nrow(prepared))
  guessed <- guess_covariates(prepared)
  covariates <- lapply(
    stats::setNames(nm = names(guessed)),
    function(type) {
      if (is.null(covariates)) {
        return(guessed[[type]])
      }
      as.character(intersect(covariates[[type]], names(prepared)))
    }
  )
  covariates$time_varying <- intersect(
    covariates$time_varying, covariates$continuous
  )
  attr(prepared, "covariates") <- covariates
  structure(
    list(
      data = prepared, raw = raw, mapping = mapping, covariates = covariates,
      name = name, unparsable = unparsable[unparsable > 0], derived = derived
    ),
    class = "pmxdchk_dataset"
  )
}

#' Whether an event is a dose record
#'
#' @param evid Numeric vector of `EVID` values.
#' @return A logical vector; `NA` is `FALSE`.
#' @noRd
is_dose <- function(evid) {
  evid %in% c(1, 4)
}

#' Whether an event is an observation record
#'
#' @param evid Numeric vector of `EVID` values.
#' @return A logical vector; `NA` is `FALSE`.
#' @noRd
is_obs <- function(evid) {
  evid %in% 0
}

#' Observed values eligible for quantitative comparisons
#'
#' A censored record can have MDV = 0 and a numeric placeholder in DV.
#'
#' @param data A mapped dataset with EVID, MDV, and DV.
#' @return One logical value per record.
#' @noRd
is_quantifiable <- function(data) {
  keep <- is_obs(data$EVID) & data$MDV %in% 0 & is.finite(data$DV)
  if ("BLQ" %in% names(data)) {
    keep <- keep & !is_positive_flag(data$BLQ)
  }
  keep
}
