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
#' and every record gets its row number in `.rowid`. Checks, plots, and
#' exports all work from the result.
#'
#' @param data A data frame, or a dataset that is already prepared.
#' @param mapping Optional named character vector mapping canonical variable
#'   names to column names.
#' @param name Optional name of the dataset, for reports and exports.
#' @return A `pmxdchk_dataset`: a list with `data` (the prepared tibble), `raw`
#'   (the dataset as it was given), `mapping`, `name`, and `unparsable` (a
#'   named integer vector: per variable expected to be numeric, the number of
#'   values that are not).
#' @noRd
prepare_dataset <- function(data, mapping = NULL, name = NULL) {
  if (inherits(data, "pmxdchk_dataset")) {
    return(data)
  }
  raw <- tibble::as_tibble(data)
  prepared <- apply_mapping(raw, mapping)
  expected <- intersect(
    c("ID", numeric_variables(), "CMT", "DVID"), names(prepared)
  )
  unparsable <- vapply(prepared[expected], n_unparsable, integer(1))
  for (variable in intersect(numeric_variables(), names(prepared))) {
    prepared[[variable]] <- to_number(prepared[[variable]])
  }
  prepared[[".rowid"]] <- seq_len(nrow(prepared))
  structure(
    list(
      data = prepared, raw = raw, mapping = mapping, name = name,
      unparsable = unparsable[unparsable > 0]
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
