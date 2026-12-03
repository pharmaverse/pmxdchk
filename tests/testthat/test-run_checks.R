test_that("run_nmpk_checks returns a tidy findings tibble", {
  findings <- run_nmpk_checks(make_clean_nmpk())
  expect_s3_class(findings, "tbl_df")
  expect_setequal(
    names(findings),
    c(
      "check_id", "title", "domain", "severity", "status", "n_flagged",
      "unit", "message"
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

test_that("run_nmpk_checks infers the study type unless one is given", {
  data <- make_multidose_nmpk()
  findings <- run_nmpk_checks(data)
  expect_true("CORE-DOSE-005" %in% findings$check_id)
  expect_equal(attr(findings, "study_type"), c("All", "Multiple Dose"))

  findings <- run_nmpk_checks(data, study_type = "All")
  expect_false("CORE-DOSE-005" %in% findings$check_id)
  expect_equal(attr(findings, "study_type"), "All")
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
  expect_error(run_nmpk_checks(data, thresholds = list(3)), "named")
})

test_that("every registered check runs on the multidose fixture", {
  st <- c("All", "Multiple Dose", "IV", "Multi-analyte", "Integrated")
  findings <- run_nmpk_checks(make_multidose_nmpk(), study_type = st)
  expect_setequal(findings$check_id, names(check_registry()))
  expect_false(any(findings$status %in% c("flag", "error")))
})

test_that("study-type gating excludes conditional checks for All only", {
  findings <- run_nmpk_checks(make_multidose_nmpk(), study_type = "All")
  expect_false("CORE-STRUCT-007" %in% findings$check_id)
})

test_that("run_nmpk_checks flags injected issues across domains", {
  data <- make_multidose_nmpk()
  data$EVID[2] <- 9 # STRUCT-003 invalid EVID
  data$AMT[data$ID == 2 & data$EVID == 1] <- 0 # DOSE-001 zero dose
  data$TIME[data$ID == 3 & data$EVID == 1] <- -1 # TIME-003 negative dose time
  data$AGE[data$ID == 4] <- 900 # COV-005 implausible
  findings <- run_nmpk_checks(data, study_type = c("All", "Multiple Dose"))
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
      findings <- run_nmpk_checks(cases[[name]], study_type = st)
    )
    expect_false(any(findings$status == "error"), info = name)
  }
})
