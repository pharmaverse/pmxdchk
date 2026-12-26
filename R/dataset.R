#' Variables that the checks read as numbers
#'
#' @return A character vector of canonical variable names.
#' @noRd
numeric_variables <- function() {
  c(
    "TIME", "NTIME", "EVID", "MDV", "DV", "AMT", "RATE", "DUR", "II", "ADDL",
    "SS", "TAD", "PLANAMT"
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

#' Select a declared endpoint and identify unambiguous dose/observation rows
#'
#' @param data Mapped columns, before numeric conversion.
#' @param pk_ytype Optional observation type to retain.
#' @return Source row numbers, observed endpoint labels and inferred events,
#'   or NULL events if unsafe.
#' @noRd
event_input <- function(data, pk_ytype = NULL) {
  rows <- seq_len(nrow(data))
  given <- "EVID" %in% names(data)
  result <- list(rows = rows, events = NULL, types = character())
  type <- known_ids(data[["YTYPE"]])
  if (given && !length(type) && is.null(pk_ytype)) return(result)
  if (!given && !all(c("AMT", "DV", "ID", "TIME") %in% names(data))) {
    if (!is.null(pk_ytype)) {
      rlang::abort("YTYPE selection needs EVID or ID, TIME, AMT and DV.")
    }
    return(result)
  }
  if (!given) {
    amt <- to_number(data$AMT)
    dv <- to_number(data$DV)
    dosing <- is.finite(amt) & amt > 0 & is.na(data$DV)
    samples <- is.na(data$AMT) & is.finite(dv)
    valid <- any(dosing) && any(samples) && all(dosing | samples)
    if ("MDV" %in% names(data)) {
      mdv <- to_number(data$MDV)
      valid <- valid && all(mdv[dosing] %in% c(1, 101)) &&
        all(mdv[samples] %in% c(0, 100))
    }
    if (!valid) {
      if (!is.null(pk_ytype)) {
        rlang::abort("YTYPE selection requires unambiguous event rows.")
      }
      return(result)
    }
  } else {
    samples <- is_obs(to_number(data$EVID))
  }
  # YTYPE on a dose or other non-observation is not a measured endpoint.
  if (length(type)) result$types <- unique(type[samples & !is.na(type)])
  if (!given) {
    if (length(result$types) > 1L && is.null(pk_ytype)) return(result)
    result$events <- as.integer(dosing)
  }
  if (!is.null(pk_ytype)) {
    if (!length(type) || length(pk_ytype) != 1L || is.na(pk_ytype) ||
          anyNA(type[samples]) || !as.character(pk_ytype) %in% type[samples]) {
      rlang::abort("Select an observed YTYPE. All observations need a YTYPE.")
    }
    keep <- !samples | type == as.character(pk_ytype)
    result$rows <- rows[keep]
    if (!given) result$events <- result$events[keep]
  }
  result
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
#' @param pk_ytype,dv_scale See `run_nmpk_checks()`.
#' @return A `pmxdchk_dataset`: a list with `data` (the prepared tibble), `raw`
#'   (the dataset as it was given), `mapping`, `covariates`, `name`,
#'   `unparsable` (a named integer vector: per variable expected to be
#'   numeric, the number of values that are not), and `derived` (the names of
#'   the variables that were not in the dataset and were worked out).
#' @noRd
prepare_dataset <- function(data, mapping = NULL, name = NULL,
                            covariates = NULL, ignore = character(),
                            pk_ytype = NULL, dv_scale = "linear") {
  if (inherits(data, "pmxdchk_dataset")) {
    if (!is.null(pk_ytype) || !identical(dv_scale, "linear")) {
      rlang::abort("Set pk_ytype and dv_scale on the original input.")
    }
    return(data)
  }
  dv_scale <- rlang::arg_match(dv_scale, c("linear", "log", "log10"))
  raw <- tibble::as_tibble(data)
  if (is.null(mapping)) {
    mapping <- guess_mapping(names(raw))
  }
  prepared <- apply_mapping(raw, mapping, ignore)
  selected <- event_input(prepared, pk_ytype)
  if (!is.null(pk_ytype)) prepared <- prepared[selected$rows, , drop = FALSE]
  expected <- intersect(
    c("ID", numeric_variables(), "CMT", "DVID"), names(prepared)
  )
  unparsable <- vapply(prepared[expected], n_unparsable, integer(1))
  for (variable in intersect(numeric_variables(), names(prepared))) {
    prepared[[variable]] <- to_number(prepared[[variable]])
  }
  derived <- character()
  if (!is.null(selected$events) && !"EVID" %in% ignore) {
    prepared$EVID <- selected$events
    derived <- "EVID"
  }
  if (!"MDV" %in% names(prepared) && "EVID" %in% names(prepared)) {
    prepared$MDV <- as.numeric(!is_obs(prepared$EVID))
    derived <- c(derived, "MDV")
  }
  if (dv_scale != "linear") {
    if (!all(c("DV", "EVID", "MDV") %in% names(prepared))) {
      rlang::abort("DV transformation requires mapped DV, EVID and MDV.")
    }
    obs <- is_quantifiable(prepared)
    values <- prepared$DV[obs]
    linear <- if (dv_scale == "log") exp(values) else 10^values
    if (any(!is.finite(linear) | linear <= 0)) {
      rlang::abort("Back-transformed DV is outside the numeric range.")
    }
    prepared$DV[obs] <- linear
  }
  prepared[[".rowid"]] <- selected$rows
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
      name = name, unparsable = unparsable[unparsable > 0], derived = derived,
      pk_ytype = pk_ytype, dv_scale = dv_scale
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
