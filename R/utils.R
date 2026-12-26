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

#' Subject keys for dosing histories and coverage checks
#'
#' @param data A mapped dataset.
#' @return A key table. A blank study label can follow the only known
#'   study for that ID, never a choice between multiple studies.
#' @noRd
subject_keys <- function(data) {
  keys <- data[, intersect(c("STUDYID", "ID"), names(data)), drop = FALSE]
  if (!all(c("STUDYID", "ID") %in% names(keys))) {
    return(keys)
  }
  study <- known_ids(keys$STUDYID)
  if (anyNA(study)) {
    id <- known_ids(keys$ID)
    known <- unique(keys[!is.na(study) & !is.na(id), , drop = FALSE])
    multiple <- duplicated(known$ID) | duplicated(known$ID, fromLast = TRUE)
    unique_study <- known[!multiple, , drop = FALSE]
    missing <- is.na(study)
    match_id <- match(keys$ID[missing], unique_study$ID)
    study[missing] <- as.character(unique_study$STUDYID[match_id])
    keys$STUDYID <- study
  }
  keys
}

#' Independent time sequences in dataset order
#'
#' @param data A mapped NMPK dataset.
#' @return A group number per subject and clock reset, in original row order.
#' @noRd
event_period <- function(data) {
  n <- nrow(data)
  if (!n) {
    return(integer())
  }
  keys <- subject_keys(data)
  subject <- dplyr::group_indices(dplyr::group_by(
    keys, dplyr::across(dplyr::everything())
  ))
  reset <- data$EVID %in% c(3, 4)
  occasion <- intersect(c("OCC", "PERIOD", "DOSNO"), names(data))
  if (!any(reset) && !length(occasion)) {
    return(subject)
  }
  # Detect clock restarts before ordering by time. A new occasion alone
  # leaves an otherwise continuous dosing history intact.
  ord <- order(subject)
  start <- !duplicated(subject[ord]) | reset[ord]
  back <- c(FALSE, diff(data$TIME[ord]) < 0)
  for (name in occasion) {
    occ <- data[[name]][ord]
    change <- c(FALSE, occ[-1] != occ[-n])
    start <- start | (back & change) %in% TRUE
  }
  period <- integer(n)
  period[ord] <- cumsum(start)
  period
}

#' Count the scheduled doses by an elapsed time without expanding ADDL rows
#'
#' @param elapsed,ii,addl Time since the initiating dose, interval and repeats.
#' @return Completed repeats, capped at ADDL.
#' @noRd
scheduled_count <- function(elapsed, ii, addl) {
  # Division can put a scheduled boundary just below the next integer.
  ratio <- elapsed / ii
  pmin(floor(ratio + 4 * .Machine$double.eps * abs(ratio)), addl)
}

#' Identify independent dose histories within a subject and clock sequence
#'
#' DRUGID explicitly connects products across compartments. In its absence
#' infer separate histories only from multiple matched dose/sample compartments.
#' A single depot and several measured compartments still share one input.
#'
#' @param data A mapped dataset.
#' @return Period keys, unresolved observations, clock-only observations and
#'   a CMT inference indicator.
#' @noRd
dose_histories <- function(data) {
  period <- event_period(data)
  dose <- is_dose(data$EVID)
  obs <- is_obs(data$EVID)
  inferred <- FALSE
  unresolved <- rep(FALSE, nrow(data))
  clock_only <- rep(FALSE, nrow(data))
  product <- rep("", nrow(data))
  if ("DRUGID" %in% names(data)) {
    product <- known_ids(data$DRUGID)
    unresolved <- obs & is.na(product)
  } else if ("CMT" %in% names(data)) {
    cmt <- known_ids(data$CMT)
    cmt[cmt %in% "0"] <- NA_character_
    # Inspect only histories with more than one distinct dosing compartment.
    keys <- unique(data.frame(period = period[dose], cmt = cmt[dose]))
    multiple <- keys$period[duplicated(keys$period)]
    rows <- which(period %in% multiple & (dose | obs))
    for (i in split(rows, period[rows])) {
      d <- i[dose[i]]
      o <- i[obs[i]]
      matched <- intersect(stats::na.omit(cmt[d]), stats::na.omit(cmt[o]))
      if (length(matched) >= 2L) {
        inferred <- TRUE
        product[i] <- cmt[i]
        unresolved[o] <- !cmt[o] %in% matched
      } else if (length(matched) == 1L && all(cmt[o] %in% matched) &&
                   length(unique(data$TIME[d])) == 1L &&
                   all(data[["ADDL"]][d] %in% c(NA, 0))) {
        # A single endpoint after simultaneous inputs has a common start
        # but no unique amount. Never take the last dose as its denominator.
        clock_only[o] <- TRUE
      } else if (length(unique(stats::na.omit(cmt[o]))) > 1L ||
                   anyDuplicated(data$TIME[d])) {
        unresolved[o] <- TRUE
      }
    }
  }
  if (anyNA(product) || any(product != "") || any(unresolved)) {
    # Never let two missing product labels match one another.
    unknown <- is.na(product) | unresolved
    key <- paste(period, product)
    period <- match(key, unique(key))
    period[unknown] <- nrow(data) + which(unknown)
    unmatched <- obs & !period %in% period[dose]
    unresolved <- unresolved | (unmatched & (is.na(product) | product != ""))
  }
  list(
    period = period, unresolved = unresolved, clock_only = clock_only,
    inferred = inferred
  )
}

#' Where each record stands after the subject's latest dose
#'
#' Tied explicit events keep their input order. A scheduled additional dose
#' starts a new interval at its scheduled time.
#'
#' @param data A mapped NMPK dataset.
#' @return A list with elapsed `time`, `first` dose indicator, reference
#'   `amount` (first dose before dosing starts), dosing `interval` and
#'   `unresolved` product references and `clock_only` shared starts.
#' @noRd
since_dose <- function(data) {
  n <- nrow(data)
  out <- list(
    time = rep(NA_real_, n), first = rep(NA, n),
    amount = rep(NA_real_, n), interval = rep(NA_integer_, n),
    unresolved = rep(FALSE, n), clock_only = rep(FALSE, n)
  )
  if (!n || !all(c("ID", "TIME", "EVID") %in% names(data))) {
    return(out)
  }
  history <- dose_histories(data)
  period <- history$period
  out$unresolved <- history$unresolved
  out$clock_only <- history$clock_only
  ord <- order(period, data$TIME)
  valid <- !is.na(data$ID) & is.finite(data$TIME)
  dose <- (is_dose(data$EVID) & valid)[ord]
  period <- period[ord]
  last <- cummax(ifelse(dose, seq_len(n), 0L))
  last[last == 0L] <- NA_integer_
  last[which(period[last] != period)] <- NA_integer_
  from <- ord[last]
  elapsed <- data$TIME[ord] - data$TIME[from]
  repeats <- rep(0, n)
  if (all(c("ADDL", "II") %in% names(data))) {
    ii <- data$II[from]
    addl <- data$ADDL[from]
    i <- which(
      is.finite(ii) & ii > 0 & is.finite(elapsed) &
        is.finite(addl) & addl > 0 & addl == floor(addl)
    )
    repeats[i] <- scheduled_count(elapsed[i], ii[i], addl[i])
    elapsed[i] <- pmax(0, elapsed[i] - repeats[i] * ii[i])

    # Extra doses do not cancel an earlier schedule. Revisit only schedules
    # that extend past the next explicit dose, up to a reset or SS = 1/3.
    starts <- i[dose[i]]
    doses <- which(dose)
    next_dose <- doses[match(starts, doses) + 1L]
    restart <- !duplicated(period)
    if ("SS" %in% names(data)) {
      restart <- restart | (dose & data$SS[ord] %in% c(1, 3))
    }
    ends <- c(which(restart)[-1] - 1L, n)[cumsum(restart)[starts]]
    times <- data$TIME[ord]
    overlap <- which(
      next_dose <= ends &
        times[next_dose] < times[starts] + ii[starts] * addl[starts]
    )
    for (j in overlap) {
      start <- starts[j]
      rows <- next_dose[j]:ends[j]
      delta <- times[rows] - times[start]
      count <- scheduled_count(delta, ii[start], addl[start])
      gap <- pmax(0, delta - count * ii[start])
      newer <- which(gap < elapsed[rows])
      target <- rows[newer]
      from[target] <- ord[start]
      elapsed[target] <- gap[newer]
      repeats[target] <- count[newer]
    }
  }
  changed <- diff(repeats) != 0 | (diff(from) != 0) %in% TRUE
  out$interval[ord] <- cumsum(!duplicated(period) | dose | c(FALSE, changed))
  if (!"AMT" %in% names(data)) {
    return(out)
  }
  first <- ord[dose][match(period, period[dose])]
  amount <- data$AMT
  amount[!is.finite(amount) | amount <= 0] <- NA_real_
  usable <- which(valid[ord] & !is.na(amount[from]))
  out$time[ord[usable]] <- elapsed[usable]
  out$first[ord[usable]] <- from[usable] == first[usable] & repeats[usable] == 0
  from[is.na(from)] <- first[is.na(from)]
  out$amount[ord] <- amount[from]
  out$amount[!valid | history$clock_only] <- NA_real_
  out$first[history$clock_only & is.finite(out$time)] <- TRUE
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
#' Labels each record with the analyte / matrix it belongs to, using `DVID`,
#' `CMT` and `ANALYTE` when they vary among observation records.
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
  for (v in intersect(c("DRUGID", "DVID", "CMT", "ANALYTE"), names(data))) {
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
    "RATE", "DUR", "SS", "ADDL", "II", "TAD", "DRUGID", "PLANAMT", "YTYPE"
  )
}
