#' Robust (MAD-based) outlier flags
#'
#' Marks robust outliers in a numeric vector. When the MAD is zero (the bulk of
#' values are identical), any value differing from the median is treated as an
#' outlier, so a lone extreme value among constants is still caught.
#'
#' @param x Numeric vector.
#' @param nmad Cutoff in MAD units.
#' @return A logical vector the length of `x`; `NA` entries are `FALSE`.
#' @importFrom stats mad median
#' @noRd
robust_outliers <- function(x, nmad) {
  center <- median(x, na.rm = TRUE)
  scale <- mad(x, na.rm = TRUE)
  out <- if (is.na(scale) || scale == 0) {
    !is.na(x) & x != center
  } else {
    !is.na(x) & abs(x - center) / scale > nmad
  }
  out[is.na(out)] <- FALSE
  out
}

#' Detect the first column name matching a pattern
#'
#' @param cols Character vector of column names.
#' @param pattern A regular expression (matched case-insensitively).
#' @return The first matching column name, or `NA_character_`.
#' @noRd
detect_col <- function(cols, pattern) {
  hit <- grep(pattern, cols, ignore.case = TRUE, value = TRUE)
  if (length(hit) == 0) NA_character_ else hit[1]
}

#' The column holding a mapped variable
#'
#' @param data A mapped NMPK dataset.
#' @param variable A canonical variable name, for example `"BLQ"`.
#' @return `variable` when the dataset has it, otherwise `NA_character_`.
#' @noRd
role_col <- function(data, variable) {
  if (variable %in% names(data)) variable else NA_character_
}

#' Whether a vector indicates a positive flag
#'
#' Treats numeric 1 and the strings "Y"/"1"/"TRUE" (any case) as positive.
#'
#' @param x A vector.
#' @return A logical vector the length of `x`; `NA` becomes `FALSE`.
#' @noRd
is_positive_flag <- function(x) {
  out <- if (is.numeric(x)) {
    x == 1
  } else {
    toupper(trimws(as.character(x))) %in% c("Y", "1", "TRUE")
  }
  out[is.na(out)] <- FALSE
  out
}

#' Tukey (boxplot) outlier flags
#'
#' Marks values beyond the boxplot fences `Q1 - k * IQR` and `Q3 + k * IQR`.
#'
#' @param x Numeric vector.
#' @param k Fence multiplier (1.5 is the conventional boxplot whisker).
#' @return A logical vector the length of `x`; `NA` entries are `FALSE`.
#' @importFrom stats quantile
#' @noRd
tukey_outliers <- function(x, k) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
  iqr <- q[2] - q[1]
  !is.na(x) & (x < q[1] - k * iqr | x > q[2] + k * iqr)
}

#' Boxplot outlier flags for a covariate
#'
#' Laboratory covariates (creatinine, CrCL, eGFR, albumin, ALT, AST, bilirubin)
#' are right-skewed, so their fences are computed on the log scale and a value
#' of zero or below is flagged. Other covariates use the original scale.
#'
#' @param x Numeric vector of covariate values.
#' @param name The covariate's column name.
#' @param k Fence multiplier.
#' @return A logical vector the length of `x`; `NA` entries are `FALSE`.
#' @noRd
covariate_outliers <- function(x, name, k) {
  lab <- grepl(
    "^(CRCL|EGFR|CREAT|SCR|ALB|ALT|AST|TBIL|BILI)(BL)?$", name,
    ignore.case = TRUE
  )
  if (!lab) {
    return(tukey_outliers(x, k))
  }
  positive <- !is.na(x) & x > 0
  log_x <- rep(NA_real_, length(x))
  log_x[positive] <- log(x[positive])
  tukey_outliers(log_x, k) | (!is.na(x) & !positive)
}

#' Reference dose amount of each record
#'
#' The amount of the subject's most recent dose record (EVID 1 or 4 with a
#' positive `AMT`) at or before the record's `TIME`; for records before the
#' first dose, the amount of the first dose. Doses implied by `ADDL` repeat the
#' amount of their record, so they need no expansion.
#'
#' @param data A mapped NMPK dataset.
#' @return A numeric vector the length of `data`; `NA` for subjects without a
#'   dose record or when `ID`, `TIME`, `EVID`, or `AMT` is absent.
#' @noRd
reference_dose <- function(data) {
  n <- nrow(data)
  if (!all(c("ID", "TIME", "EVID", "AMT") %in% names(data))) {
    return(rep(NA_real_, n))
  }
  id <- as.character(data$ID)
  amt <- data$AMT
  is_dose <- data$EVID %in% c(1, 4) &
    !is.na(amt) & amt > 0
  ord <- order(id, data$TIME, !is_dose)
  id <- id[ord]
  amt <- amt[ord]
  is_dose <- is_dose[ord]

  # Row of the latest dose so far, kept only when it is the same subject's.
  last <- cummax(ifelse(is_dose, seq_len(n), 0L))
  last[last == 0] <- NA
  same_subject <- !is.na(last) & !is.na(id) & id[last] == id
  dose <- ifelse(same_subject, amt[last], NA_real_)
  first <- which(is_dose & !duplicated(ifelse(is_dose, id, NA)))
  before <- is.na(dose) & !is.na(id)
  dose[before] <- amt[first][match(id[before], id[first])]

  out <- numeric(n)
  out[ord] <- dose
  out
}

#' Where each record stands after the subject's latest dose
#'
#' The latest dose of a record is the subject's latest dose record (`EVID` 1
#' or 4 with a positive `AMT`) at or before the record's `TIME`.
#'
#' @param data A mapped NMPK dataset.
#' @return A list of two vectors the length of `data`: `time`, the time since
#'   the latest dose, counting the doses implied by `ADDL` and `II` on its
#'   record, and `first`, whether that dose is the subject's first. Both are
#'   `NA` for records before the subject's first dose or when `ID`, `TIME`,
#'   `EVID`, or `AMT` is absent.
#' @noRd
since_dose <- function(data) {
  n <- nrow(data)
  if (!all(c("ID", "TIME", "EVID", "AMT") %in% names(data))) {
    return(list(time = rep(NA_real_, n), first = rep(NA, n)))
  }
  id <- as.character(data$ID)
  dosed <- is_dose(data$EVID) & !is.na(data$AMT) & data$AMT > 0
  ord <- order(id, data$TIME, !dosed)
  last <- cummax(ifelse(dosed[ord], seq_len(n), 0L))
  last[last == 0] <- NA
  from <- ord[last]
  elapsed <- ifelse(id[from] == id[ord], data$TIME[ord] - data$TIME[from], NA)
  repeats <- rep(0, n)
  if (all(c("ADDL", "II") %in% names(data))) {
    ii <- data$II[from]
    repeats <- pmin(floor(elapsed / ii), data$ADDL[from])
    repeats[!(repeats > 0 & ii > 0) %in% TRUE] <- 0
    elapsed <- elapsed - ifelse(repeats > 0, repeats * ii, 0)
  }
  opening <- dosed[ord] & !duplicated(paste(id[ord], dosed[ord]))
  first <- ifelse(is.na(elapsed), NA, opening[last] & repeats == 0)
  out <- list(time = numeric(n), first = logical(n))
  out$time[ord] <- elapsed
  out$first[ord] <- first
  out
}

#' Whether a pattern is part of the study design
#'
#' Something seen in more than one subject in ten, and in at least three, is
#' taken as a feature of the study rather than an error in those subjects.
#'
#' @param n Number of subjects, or subject-occasions, showing the pattern.
#' @param total Number assessed.
#' @return `TRUE` or `FALSE`.
#' @noRd
by_design <- function(n, total) {
  n >= 3 && n > total / 10
}

#' Observation grouping label
#'
#' Labels each record with the analyte / matrix it belongs to, using `DVID` and
#' `CMT` only when they take more than one value among observation records.
#' Distribution-based checks compare like with like within this group.
#'
#' @param data A mapped NMPK dataset.
#' @return A character vector the length of `data`; `""` when ungrouped.
#' @noRd
obs_group <- function(data) {
  obs <- if ("EVID" %in% names(data)) {
    data$EVID %in% 0
  } else {
    rep(TRUE, nrow(data))
  }
  grp <- rep("", nrow(data))
  for (v in intersect(c("DVID", "CMT"), names(data))) {
    x <- data[[v]]
    if (length(unique(x[obs & !is.na(x)])) > 1) {
      grp <- paste0(grp, v, "=", x, " ")
    }
  }
  trimws(grp)
}

#' Guess the covariates of a dataset
#'
#' Proposes which columns are covariates, from their names and values. Used
#' when [run_nmpk_checks()] is not told; the app shows the guess for
#' confirmation.
#'
#' * `continuous`: `AGE`, `WT`, `BMI`, and numeric columns named like common
#'   covariates (height, BSA, renal and hepatic laboratory values, with or
#'   without a `BL` suffix).
#' * `categorical`: `SEX`, `RACE`, `ETHNIC`, `COUNTRY`.
#' * `time_varying`: the continuous covariates, other than those with a `BL`
#'   suffix, that take more than one value in more than one subject in ten
#'   (and in at least three). A covariate that varies in fewer subjects is
#'   treated as fixed, so that those subjects are reported as inconsistent.
#'
#' @param data A data frame with canonical variable names, see
#'   [guess_mapping()].
#' @return A list of three character vectors of column names: `continuous`,
#'   `categorical`, and `time_varying`.
#' @export
#' @examples
#' guess_covariates(adppk_example)
guess_covariates <- function(data) {
  list(
    continuous = continuous_covariates(data),
    categorical = intersect(
      c("SEX", "RACE", "ETHNIC", "COUNTRY"), names(data)
    ),
    time_varying = time_varying_covariates(data)
  )
}

#' The covariates of a dataset
#'
#' @param data A mapped NMPK dataset.
#' @return The covariates settled when the dataset was prepared, see
#'   `prepare_dataset()`; for a data frame that was not prepared, the guess of
#'   [guess_covariates()].
#' @noRd
covariates <- function(data) {
  attr(data, "covariates") %||% guess_covariates(data)
}

#' Continuous covariates named like common ones
#'
#' The canonical `AGE`, `WT`, `BMI` plus numeric columns named like common
#' baseline covariates (height, BSA, renal and hepatic labs, with or without a
#' `BL` suffix).
#'
#' @param data A mapped NMPK dataset.
#' @return A character vector of column names.
#' @noRd
continuous_covariates <- function(data) {
  other <- grep(
    "^(HT|HEIGHT|BSA|CRCL|EGFR|CREAT|SCR|ALB|ALT|AST|TBIL|BILI)(BL)?$",
    names(data), ignore.case = TRUE, value = TRUE
  )
  other <- other[vapply(data[other], is.numeric, logical(1))]
  union(intersect(c("AGE", "WT", "BMI"), names(data)), other)
}

#' Continuous covariates that are time-varying by design
#'
#' A covariate is treated as time-varying when the subjects in which it takes
#' more than one value are enough to be the design of the study, see
#' `by_design()`. Columns with a `BL` suffix are baseline by definition.
#' Covariates that vary in only a few subjects are treated as fixed, so those
#' subjects are reported as inconsistencies.
#'
#' @param data A mapped NMPK dataset.
#' @return A character vector of column names.
#' @noRd
time_varying_covariates <- function(data) {
  covs <- grep("BL$", continuous_covariates(data), value = TRUE, invert = TRUE)
  if (!"ID" %in% names(data)) {
    return(character())
  }
  varies <- vapply(covs, function(cv) {
    n <- tapply(data[[cv]], data$ID, function(x) length(unique(x[!is.na(x)])))
    by_design(sum(n > 1), length(n))
  }, logical(1))
  covs[varies]
}

#' Plausibility ranges for common covariates
#'
#' Conservative physiological limits used by `CORE-COV-005`. Values below
#' `lower` or above `upper` are implausible in any human population.
#'
#' @return A tibble with columns `covariate`, `pattern` (regular expression
#'   matched against column names), `lower`, `upper`, and `unit`.
#' @noRd
cov_plausibility_rules <- function() {
  tibble::tibble(
    covariate = c("Age", "Body weight", "BMI", "Height", "CrCL", "eGFR"),
    pattern = c(
      "^AGE$", "^(WT|WEIGHT)(BL)?$", "^BMI(BL)?$", "^(HT|HEIGHT)(BL)?$",
      "^CRCL(BL)?$", "^EGFR(BL)?$"
    ),
    lower = c(0, 0.2, 5, 20, 0, 0),
    upper = c(120, 500, 100, 250, 500, 300),
    unit = c("years", "kg", "kg/m2", "cm", "mL/min", "mL/min/1.73m2")
  )
}

#' The NONMEM variables shown when records are listed for review
#'
#' One order for the app, the report, and the profile browser.
#'
#' @return A character vector of canonical variable names.
#' @noRd
review_columns <- function() {
  c(
    "TIME", "NTIME", "EVID", "MDV", "DV", "AMT", "CMT", "DVID", "OCC",
    "RATE", "DUR", "SS", "ADDL", "II"
  )
}
