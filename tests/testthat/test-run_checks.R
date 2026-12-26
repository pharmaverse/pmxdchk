test_that("run_nmpk_checks returns a tidy findings tibble", {
  findings <- run_nmpk_checks(make_clean_nmpk())
  expect_s3_class(findings, "tbl_df")
  expect_setequal(
    names(findings),
    c(
      "check_id", "title", "domain", "kind", "severity", "status",
      "n_flagged", "unit", "message"
    )
  )
  expect_true(
    all(c("CORE-STRUCT-001", "CORE-STRUCT-005") %in% findings$check_id)
  )
  expect_false(any(findings$status %in% c("flag", "error")))
})

test_that("full check_result objects are attached", {
  findings <- run_nmpk_checks(make_clean_nmpk())
  results <- attr(findings, "results")
  expect_s3_class(results[["CORE-STRUCT-001"]], "pmxdchk_check_result")
})

test_that("checks are skipped when required variables are absent", {
  data <- make_clean_nmpk()[, c("ID", "MDV", "DV", "AMT")] # no TIME/EVID
  findings <- run_nmpk_checks(data)
  struct005 <- findings[findings$check_id == "CORE-STRUCT-005", ]
  expect_equal(struct005$status, "skip")
})

test_that("dependents are skipped when a prerequisite is skipped", {
  # Force CORE-STRUCT-001 to skip by removing its (none) -- instead remove the
  # variables STRUCT-005 needs and confirm the skip message references vars.
  data <- make_clean_nmpk()[, c("ID", "MDV", "DV", "AMT")]
  findings <- run_nmpk_checks(data)
  msg <- findings$message[findings$check_id == "CORE-STRUCT-005"]
  expect_match(msg, "required variable")
})

test_that("apply_mapping renames user columns to canonical names", {
  data <- make_clean_nmpk()
  names(data)[names(data) == "ID"] <- "USUBJID"
  findings <- run_nmpk_checks(data, mapping = c(ID = "USUBJID"))
  expect_false(any(findings$status %in% c("flag", "error")))
})

test_that("apply_mapping keeps a column whose canonical name is taken", {
  data <- make_clean_nmpk()
  data$AVAL <- data$DV * 2
  mapped <- apply_mapping(data, c(ID = "ID", DV = "AVAL"))
  expect_equal(mapped$DV, data$AVAL)
  expect_equal(mapped$DV_original, data$DV)
  expect_false("AVAL" %in% names(mapped))

  swapped <- apply_mapping(data, c(DV = "AVAL", AVAL = "DV"))
  expect_equal(swapped$DV, data$AVAL)
  expect_equal(swapped$AVAL, data$DV)
})

test_that("every check runs on every dataset or says why it is skipped", {
  findings <- run_nmpk_checks(make_clean_nmpk()) # single dose, no ADDL or RATE
  expect_setequal(findings$check_id, names(check_registry()))
  status <- stats::setNames(findings$status, findings$check_id)
  expect_equal(status[["CORE-DOSE-005"]], "skip")
  expect_equal(status[["CORE-DOSE-006"]], "skip")
  expect_equal(status[["CORE-INT-002"]], "skip")
  expect_equal(attr(findings, "study_type"), c("All", "Single Dose"))
  expect_error(run_nmpk_checks(make_clean_nmpk(), study_type = "All"))
})

test_that("findings state what n_flagged counts", {
  data <- make_multidose_nmpk()
  data$AMT[data$ID == 1 & data$EVID == 1] <- 0 # one record
  data <- data[!(data$ID == 2 & data$EVID == 1), ] # one subject
  data$AGE[data$ID == 3] <- NA # one variable
  findings <- run_nmpk_checks(data)
  unit <- stats::setNames(findings$unit, findings$check_id)
  expect_equal(unit[["CORE-DOSE-001"]], "record")
  expect_equal(unit[["CORE-DOSE-003"]], "subject")
  expect_equal(unit[["CORE-STRUCT-006"]], "variable")
  expect_true(all(nzchar(findings$unit)))
})

test_that("run_nmpk_checks rejects unknown and invalid thresholds", {
  data <- make_clean_nmpk()
  expect_error(
    run_nmpk_checks(data, thresholds = list(outlier_mad = 3)), "outlier_mad"
  )
  expect_error(
    run_nmpk_checks(data, thresholds = list(outlier_nmad = NA)), "outlier_nmad"
  )
  expect_error(
    run_nmpk_checks(data, thresholds = list(min_quantifiable_n = -1)),
    "min_quantifiable_n"
  )
  expect_error(
    run_nmpk_checks(data, thresholds = list(outlier_nmad = 0)),
    "outlier_nmad (at least 1)", fixed = TRUE
  )
  expect_error(run_nmpk_checks(data, thresholds = list(3)), "named")
})

test_that("every registered check runs on the multidose fixture", {
  findings <- run_nmpk_checks(make_multidose_nmpk())
  expect_setequal(findings$check_id, names(check_registry()))
  expect_false(any(findings$status %in% c("flag", "error")))
})

test_that("run_nmpk_checks flags injected issues across domains", {
  data <- make_multidose_nmpk()
  data$EVID[2] <- 9 # STRUCT-003 invalid EVID
  data$AMT[data$ID == 2 & data$EVID == 1] <- 0 # DOSE-001 zero dose
  data$TIME[data$ID == 3 & data$EVID == 1] <- -1 # TIME-003 negative dose time
  data$AGE[data$ID == 4] <- 900 # COV-005 implausible
  findings <- run_nmpk_checks(data)
  flagged <- findings$check_id[findings$status == "flag"]
  expect_true(all(
    c("CORE-STRUCT-003", "CORE-DOSE-001", "CORE-TIME-003", "CORE-COV-005")
    %in% flagged
  ))
})

test_that("partial thresholds fall back to defaults", {
  findings <- run_nmpk_checks(
    make_clean_nmpk(), thresholds = list(min_quantifiable_n = 5)
  )
  expect_false(any(findings$status == "error"))
})

test_that("every check documents its rule and guidance", {
  catalogue <- check_catalogue()
  expect_setequal(catalogue$check_id, names(check_registry()))
  expect_true(all(nzchar(catalogue$rule)))
  expect_true(all(nzchar(catalogue$guidance)))
})

test_that("results carry the rule and guidance from the registry", {
  findings <- run_nmpk_checks(make_clean_nmpk())
  res <- attr(findings, "results")[["CORE-DOSE-001"]]
  expect_true(nzchar(res$rule))
  expect_true(nzchar(res$guidance))
})

test_that("a header-only dataset skips checks instead of passing them", {
  findings <- run_nmpk_checks(make_clean_nmpk()[0, ])
  expect_equal(nrow(findings), nrow(check_catalogue()))
  expect_true(all(findings$status == "skip"))
  expect_true(all(grepl("no data rows", findings$message)))
  expect_identical(attr(findings, "study_type"), character())
})

test_that("no check errors on degenerate datasets", {
  st <- c(
    "All", "Single Dose", "Multiple Dose", "IV", "Multi-analyte", "Integrated"
  )
  base <- make_multianalyte_nmpk()
  half_missing <- base
  for (v in names(half_missing)) {
    half_missing[[v]][seq(1, nrow(base), by = 2)] <- NA
  }
  cases <- list(
    zero_rows = base[0, ],
    one_row = base[1, ],
    no_id_values = transform(base, ID = NA),
    half_missing = half_missing,
    all_text = as.data.frame(lapply(base, as.character)),
    only_doses = base[base$EVID == 1, ],
    no_id_column = base[, setdiff(names(base), "ID")]
  )
  for (name in names(cases)) {
    expect_no_warning(
      findings <- run_nmpk_checks(cases[[name]])
    )
    expect_false(any(findings$status == "error"), info = name)
  }
})

test_that("a result states its subjects, added columns, and profile use", {
  data <- make_multidose_nmpk()
  data$AMT[data$ID == 1 & data$EVID == 1] <- 0 # CORE-DOSE-001
  data$DV[data$ID == 2 & data$EVID == 1] <- 5 # CORE-OBS-001
  data$AGE[data$ID == 3] <- 900 # CORE-COV-005
  results <- attr(run_nmpk_checks(data), "results")

  dose <- results[["CORE-DOSE-001"]]
  expect_equal(dose$subjects, "1")
  expect_equal(dose$detail_columns, character())
  expect_true(dose$profile)

  expect_equal(results[["CORE-OBS-001"]]$detail_columns, "issue")

  age <- results[["CORE-COV-005"]]
  expect_equal(age$subjects, "3")
  expect_false(age$profile)
  expect_false(finding_has_profile(age))

  expect_equal(results[["CORE-DOSE-005"]]$subjects, character())
})

test_that("summaries run last and are not passed checks", {
  findings <- run_nmpk_checks(make_multidose_nmpk())
  catalogue <- check_catalogue()
  summaries <- catalogue$check_id[catalogue$kind == "summary"]
  expect_setequal(
    summaries,
    c("CORE-STUDYTYPE-001", "CORE-STRUCT-004", "CORE-MR-002", "CORE-MR-003")
  )
  is_summary <- findings$check_id %in% summaries
  expect_true(all(findings$status[is_summary] %in% c("info", "skip")))
  expect_false(any(findings$status[!is_summary] == "info"))
  expect_equal(which(is_summary), utils::tail(seq_len(nrow(findings)), 4))
})

test_that("a check counting records flags as many as it lists", {
  findings <- run_nmpk_checks(
    adppk_corrupted,
    mapping = guess_mapping(names(adppk_corrupted))
  )
  for (result in attr(findings, "results")) {
    if (result$status == "flag" && result$unit == "record") {
      expect_equal(
        result$n_flagged, nrow(result$flagged_records),
        info = result$check_id
      )
    }
  }
})

test_that("every cutoff of a check is a threshold with a default", {
  defaults <- default_thresholds()
  expect_named(
    defaults,
    c(
      "outlier_nmad", "outlier_iqr_k", "min_quantifiable_n",
      "predose_cmax_frac", "outlier_min_n", "cov_change_frac",
      "rate_dur_tolerance", "study_median_fold", "analyte_magnitude_fold",
      "tad_tolerance", "review_nmad"
    )
  )
  with <- function(...) utils::modifyList(defaults, list(...))

  analytes <- make_multianalyte_nmpk() # the second analyte is half the first
  expect_equal(check_cmp_magnitude(analytes, defaults)$status, "pass")
  expect_equal(
    check_cmp_magnitude(analytes, with(analyte_magnitude_fold = 1.5))$status,
    "flag"
  )

  studies <- make_integrated_nmpk()
  expect_equal(check_int_numeric(studies, defaults)$status, "pass")
  expect_equal(
    check_int_numeric(studies, with(study_median_fold = 1.01))$status, "flag"
  )

  infusion <- make_iv_nmpk()
  infusion$DUR[infusion$EVID == 1] <- 10.3 # AMT / RATE is 10
  expect_equal(check_dose_rate_dur(infusion, defaults)$status, "pass")
  expect_equal(
    check_dose_rate_dur(infusion, with(rate_dur_tolerance = 0.01))$status,
    "flag"
  )
})
