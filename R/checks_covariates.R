#' CORE-COV-001: Fixed covariate consistency within subject
#'
#' Flags subjects whose fixed covariates take more than one distinct value
#' across their records. Fixed covariates are SEX, RACE, ETHNIC, COUNTRY, and
#' every continuous covariate that is not time-varying by design (see
#' `time_varying_covariates()`).
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_cov_fixed_consistency <- function(data, thresholds) {
  covs <- c(
    covariates(data)$categorical,
    setdiff(covariates(data)$continuous, covariates(data)$time_varying)
  )
  if (length(covs) == 0 || !"ID" %in% names(data)) {
    return(result_skip("No fixed covariates available to check."))
  }

  flagged <- list()
  id <- as.character(data$ID)
  for (cv in covs) {
    value <- as.character(data[[cv]])
    first <- !is.na(id) & !is.na(value) &
      !duplicated(paste(id, value, sep = "\r"))
    bad <- first & id %in% id[first][duplicated(id[first])]
    if (any(bad)) {
      values <- tapply(
        value[bad], id[bad], function(x) paste(sort(x), collapse = " | ")
      )
      flagged[[cv]] <- tibble::tibble(
        ID = names(values), variable = cv,
        values = unname(as.character(values))
      )
    }
  }

  if (length(flagged) == 0) {
    return(result_pass("Fixed covariates are constant within each subject."))
  }
  tab <- dplyr::bind_rows(flagged)
  result_flag(
    message = paste0(
      nrow(tab), " subject-covariate(s) with inconsistent fixed values (",
      paste(unique(tab$variable), collapse = ", "), ")."
    ),
    n_flagged = nrow(tab),
    summary_table = tab,
    subject_list = tibble::tibble(ID = unique(tab$ID))
  )
}

#' CORE-COV-004: Continuous covariate outlier detection
#'
#' At the subject level (first record per subject), flags continuous covariates
#' outside the boxplot fences, using `thresholds$outlier_iqr_k`. Laboratory
#' covariates are assessed on the log scale (see `covariate_outliers()`).
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `outlier_iqr_k`.
#' @return A partial check result.
#' @noRd
check_cov_outliers <- function(data, thresholds) {
  covs <- covariates(data)$continuous
  if (length(covs) == 0 || !"ID" %in% names(data)) {
    return(result_skip("No continuous covariates available to review."))
  }

  first <- data[!duplicated(data$ID), c("ID", covs), drop = FALSE]
  flagged <- list()
  for (cv in covs) {
    x <- suppressWarnings(as.numeric(first[[cv]]))
    if (sum(!is.na(x)) < thresholds$outlier_min_n) next
    out <- which(covariate_outliers(x, cv, thresholds$outlier_iqr_k))
    if (length(out) > 0) {
      flagged[[cv]] <- tibble::tibble(
        ID = as.character(first$ID[out]), variable = cv, value = x[out]
      )
    }
  }

  if (length(flagged) == 0) {
    return(result_pass(paste0(
      "No outliers among ", length(covs), " continuous covariate(s)."
    )))
  }
  tab <- dplyr::bind_rows(flagged)
  result_flag(
    message = paste0(
      nrow(tab), " covariate value(s) outside the boxplot fences (",
      paste(names(flagged), collapse = ", "), ")."
    ),
    n_flagged = nrow(tab),
    summary_table = tab,
    subject_list = tibble::tibble(ID = unique(tab$ID))
  )
}

#' CORE-COV-005: Implausible common covariate values
#'
#' Flags covariate values outside the fixed physiological limits in
#' `cov_plausibility_rules()`.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_cov_implausible <- function(data, thresholds) {
  rules <- cov_plausibility_rules()
  rules$variable <- vapply(
    rules$pattern, function(p) detect_col(names(data), p), character(1),
    USE.NAMES = FALSE
  )
  rules <- rules[!is.na(rules$variable), ]
  if (nrow(rules) == 0 || !"ID" %in% names(data)) {
    return(result_skip("No covariates with plausibility rules present."))
  }

  flagged <- list()
  for (i in seq_len(nrow(rules))) {
    x <- suppressWarnings(as.numeric(data[[rules$variable[i]]]))
    bad <- which(x < rules$lower[i] | x > rules$upper[i])
    if (length(bad) > 0) {
      flagged[[i]] <- tibble::tibble(
        ID = as.character(data$ID[bad]), variable = rules$variable[i],
        value = x[bad],
        plausible_range = paste0(
          rules$lower[i], " - ", rules$upper[i], " ", rules$unit[i]
        )
      )
    }
  }

  if (length(flagged) == 0) {
    return(result_pass("No implausible covariate values detected."))
  }
  tab <- dplyr::distinct(dplyr::bind_rows(flagged))
  result_flag(
    message = paste0(
      nrow(tab), " implausible covariate value(s) (",
      paste(unique(tab$variable), collapse = ", "), ")."
    ),
    n_flagged = nrow(tab),
    summary_table = tab,
    subject_list = tibble::tibble(ID = unique(tab$ID))
  )
}

#' CORE-COV-002: Character-numeric mapping consistency
#'
#' For paired character/numeric variables detected by the `X` / `XN` naming
#' convention (e.g. SEX/SEXN), flags pairs whose label-to-code mapping is not
#' one-to-one.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_cov_char_numeric <- function(data, thresholds) {
  cols <- names(data)
  pairs <- cols[paste0(cols, "N") %in% cols]
  if (length(pairs) == 0) {
    return(result_skip("No paired character/numeric covariates detected."))
  }

  bad <- list()
  for (lab in pairs) {
    code <- paste0(lab, "N")
    d <- unique(data.frame(
      l = as.character(data[[lab]]), c = as.character(data[[code]]),
      stringsAsFactors = FALSE
    ))
    d <- d[!is.na(d$l) & !is.na(d$c), ]
    if (nrow(d) == 0) next
    l2c <- tapply(d$c, d$l, function(x) length(unique(x)))
    c2l <- tapply(d$l, d$c, function(x) length(unique(x)))
    conflict <- d$l %in% names(l2c)[l2c > 1] | d$c %in% names(c2l)[c2l > 1]
    if (any(conflict)) {
      bad[[lab]] <- tibble::tibble(
        pair = paste0(lab, "/", code),
        label = d$l[conflict], code = d$c[conflict]
      )
    }
  }

  if (length(bad) == 0) {
    return(result_pass("Paired character/numeric covariates map one-to-one."))
  }
  tab <- dplyr::bind_rows(bad)
  result_flag(
    message = paste0(
      length(bad), " covariate pair(s) with inconsistent mapping: ",
      paste(unique(tab$pair), collapse = ", "), "."
    ),
    n_flagged = length(bad),
    summary_table = tab
  )
}

#' CORE-COV-003: Possible character truncation
#'
#' Flags character variables where a large share of values share the maximum
#' string length, a possible sign of truncation at a transport limit.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list (unused).
#' @return A partial check result.
#' @noRd
check_cov_truncation <- function(data, thresholds) {
  char_cols <- names(data)[vapply(
    data, function(x) is.character(x) || is.factor(x), logical(1)
  )]
  char_cols <- grep("^\\.", char_cols, value = TRUE, invert = TRUE)

  bad <- list()
  for (cv in char_cols) {
    x <- as.character(data[[cv]])
    x <- x[!is.na(x) & x != ""]
    if (length(x) == 0) next
    lens <- nchar(x)
    max_len <- max(lens)
    if (max_len < 20) next
    frac_at_max <- mean(lens == max_len)
    if (frac_at_max >= 0.2 && length(unique(x[lens == max_len])) >= 2) {
      bad[[cv]] <- tibble::tibble(
        variable = cv, max_length = max_len,
        pct_at_max = round(100 * frac_at_max, 1)
      )
    }
  }

  if (length(bad) == 0) {
    return(result_pass("No signs of character truncation."))
  }
  result_flag(
    message = paste0(
      length(bad), " character variable(s) with possible truncation."
    ),
    n_flagged = length(bad),
    summary_table = dplyr::bind_rows(bad)
  )
}

#' CORE-COV-006: Time-varying covariate change review
#'
#' For covariates that are time-varying by design (see
#' `time_varying_covariates()`), flags records outside the overall boxplot
#' fences (`thresholds$outlier_iqr_k`, see `covariate_outliers()`) and relative
#' changes above 50% between
#' consecutive records of a subject.
#'
#' @param data A mapped NMPK dataset.
#' @param thresholds A thresholds list; uses `outlier_iqr_k`.
#' @return A partial check result.
#' @noRd
check_cov_time_varying <- function(data, thresholds) {
  cand <- covariates(data)$time_varying
  if (length(cand) == 0) {
    return(result_skip("No time-varying covariates detected."))
  }
  time <- data$TIME
  ord <- order(as.character(data$ID), time)
  same_id <- c(FALSE, data$ID[ord][-1] == data$ID[ord][-length(ord)])

  flagged <- list()
  for (cv in cand) {
    x <- suppressWarnings(as.numeric(data[[cv]]))
    xo <- x[ord]
    previous <- c(NA, xo[-length(xo)])
    jump <- rep(FALSE, nrow(data))
    jump[ord] <- same_id &
      abs(xo - previous) > thresholds$cov_change_frac * abs(previous)
    reason <- rep(NA_character_, nrow(data))
    reason[which(jump)] <- paste0(
      "change above ", 100 * thresholds$cov_change_frac,
      "% from previous record"
    )
    reason[
      covariate_outliers(x, cv, thresholds$outlier_iqr_k)
    ] <- "outside overall boxplot fences"
    hit <- which(!is.na(reason))
    if (length(hit) > 0) {
      flagged[[cv]] <- tibble::tibble(
        ID = as.character(data$ID[hit]), TIME = time[hit], variable = cv,
        value = x[hit], reason = reason[hit]
      )
    }
  }

  if (length(flagged) == 0) {
    return(result_pass(paste0(
      "No unusual values in time-varying covariate(s): ",
      paste(cand, collapse = ", "), "."
    )))
  }
  tab <- dplyr::bind_rows(flagged)
  result_flag(
    message = paste0(
      nrow(tab), " unusual time-varying covariate value(s) (",
      paste(unique(tab$variable), collapse = ", "), ")."
    ),
    n_flagged = nrow(tab),
    summary_table = tab,
    subject_list = tibble::tibble(ID = unique(tab$ID))
  )
}

#' Register the covariates checks
#'
#' The identifier, severity, rule, and guidance of each check in this file,
#' the variables it needs, and the checks that must have run before it.
#'
#' @return Invisibly `NULL`.
#' @noRd
register_covariates_checks <- function() {
  register_check(
    id = "CORE-COV-004",
    fn = check_cov_outliers,
    title = "Continuous Covariate Outlier Detection",
    domain = "covariates",
    severity = "Medium",
    profile = FALSE,
    unit = "value",
    min_vars = "ID",
    rule = paste0(
      "Using one value per subject, flags continuous covariates outside ",
      "the boxplot fences Q1 - k x IQR and Q3 + k x IQR, where k is the ",
      "boxplot fence set in the thresholds (default 3, Tukey's far-out ",
      "limit). ",
      "Laboratory covariates (creatinine, CrCL, eGFR, albumin, ALT, AST, ",
      "bilirubin) are right-skewed and are assessed on the log scale; a ",
      "value of zero or below is flagged."
    ),
    guidance = paste0(
      "Verify flagged values against the source. Extreme but real values ",
      "can stay; unit errors such as lb versus kg must be corrected."
    )
  )

  register_check(
    id = "CORE-COV-001",
    fn = check_cov_fixed_consistency,
    title = "Fixed Covariate Consistency Within Subject",
    domain = "covariates",
    severity = "High",
    profile = FALSE,
    unit = "subject-covariate",
    min_vars = "ID",
    rule = paste0(
      "Categorical covariates and continuous covariates that are not ",
      "time-varying must have one value per subject. Unless the ",
      "covariates are stated, SEX, RACE, ETHNIC, and COUNTRY are taken ",
      "as categorical, and a continuous covariate as time-varying when ",
      "its name does not end in BL and it changes in more than one ",
      "subject in ten (and in at least three)."
    ),
    guidance = paste0(
      "Correct the inconsistent records. If the covariate is meant to be ",
      "time-varying, the flagged subjects are the exception worth ",
      "checking."
    )
  )

  register_check(
    id = "CORE-COV-005",
    fn = check_cov_implausible,
    title = "Implausible Common Covariate Values",
    domain = "covariates",
    severity = "High",
    profile = FALSE,
    unit = "value",
    min_vars = "ID",
    rule = paste0(
      "Fixed physiological limits, not data-driven: age 0-120 years, ",
      "weight 0.2-500 kg, BMI 5-100 kg/m2, height 20-250 cm, CrCL 0-500 ",
      "mL/min, eGFR 0-300 mL/min/1.73m2. Values outside are flagged."
    ),
    guidance = paste0(
      "These values are impossible in any population. Check for unit ",
      "errors and missing-value codes such as -99."
    )
  )

  register_check(
    id = "CORE-COV-002",
    fn = check_cov_char_numeric,
    title = "Character-Numeric Mapping Consistency",
    domain = "covariates",
    severity = "High",
    profile = FALSE,
    unit = "variable pair",
    min_vars = character(),
    requires = "CORE-STRUCT-003",
    rule = paste0(
      "For each label / code pair named X and XN (for example SEX and ",
      "SEXN), every label must map to one code and every code to one ",
      "label."
    ),
    guidance = paste0(
      "Fix the decode in the dataset programming so that the numeric ",
      "covariate used in the model matches its label."
    )
  )

  register_check(
    id = "CORE-COV-003",
    fn = check_cov_truncation,
    title = "Possible Character Truncation",
    domain = "covariates",
    severity = "Medium",
    profile = FALSE,
    unit = "variable",
    min_vars = character(),
    requires = c("CORE-STRUCT-001", "CORE-STRUCT-003"),
    rule = paste0(
      "Flags character variables at least 20 characters long where 20% or ",
      "more of the values have exactly the maximum length, which suggests ",
      "truncation at a transport limit."
    ),
    guidance = paste0(
      "Compare with the source values and increase the variable length if ",
      "they were cut."
    )
  )

  register_check(
    id = "CORE-COV-006",
    fn = check_cov_time_varying,
    title = "Time-Varying Covariate Change Review",
    domain = "covariates",
    severity = "Medium",
    profile = FALSE,
    unit = "value",
    min_vars = c("ID", "TIME"),
    requires = c("CORE-TIME-001", "CORE-COV-004"),
    rule = paste0(
      "For covariates that change within most subjects, flags records ",
      "outside the overall boxplot fences (k from Settings, on the log ",
      "scale for laboratory covariates) and changes of more than the ",
      "covariate change cutoff (default 50%) between consecutive records ",
      "of a subject."
    ),
    guidance = paste0(
      "Check flagged values against the source vital signs or laboratory ",
      "data."
    )
  )

  invisible(NULL)
}
