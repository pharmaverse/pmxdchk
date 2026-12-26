test_that("CORE-DOSE-001 passes on valid AMT", {
  res <- check_dose_amt_validity(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-DOSE-001 flags zero dose amount", {
  data <- make_clean_nmpk()
  data$AMT[data$EVID == 1][1] <- 0
  res <- check_dose_amt_validity(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 1L)
})

test_that("CORE-DOSE-001 flags non-zero AMT on an observation", {
  data <- make_clean_nmpk()
  data$AMT[data$EVID == 0][1] <- 50
  res <- check_dose_amt_validity(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-DOSE-002 flags a dose amount outlier", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1][1] <- 1e6
  res <- check_dose_distribution(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-DOSE-003 flags subjects with observations but no dose", {
  data <- make_multidose_nmpk()
  data <- data[!(data$ID == 1 & data$EVID == 1), ]
  res <- check_dose_obs_no_dose(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_true(1 %in% res$subject_list$ID)
})

test_that("CORE-DOSE-004 flags dosed subjects without quantifiable obs", {
  data <- make_multidose_nmpk()
  data$MDV[data$ID == 1 & data$EVID == 0] <- 1
  res <- check_dose_dose_no_obs(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_true(1 %in% res$subject_list$ID)
})

test_that("a dose and samples in different studies cannot cover each other", {
  data <- bench_rich(2)
  data$STUDYID <- ifelse(data$ID == 1 & data$EVID == 0, "B", "A")
  th <- default_thresholds()
  missing_dose <- check_dose_obs_no_dose(data, th)
  missing_obs <- check_dose_dose_no_obs(data, th)
  expect_equal(missing_dose$subject_list$STUDYID, "B")
  expect_equal(missing_obs$subject_list$STUDYID, "A")
  expect_equal(missing_dose$subject_list$ID, 1)
  expect_equal(missing_obs$subject_list$ID, 1)
})

test_that("blank study labels do not separate doses from unambiguous samples", {
  data <- bench_pooled()
  doses <- data$EVID == 1
  data$STUDYID[doses] <- rep(c(NA, "  "), 15)
  th <- default_thresholds()
  expect_equal(check_dose_obs_no_dose(data, th)$status, "pass")
  expect_equal(check_dose_dose_no_obs(data, th)$status, "pass")
  expect_equal(since_dose(data)$time, data$TIME)
  data$ID[data$ID == 16] <- 1
  times <- since_dose(data)$time
  expect_true(all(is.na(times[data$ID == 1 & !doses])))
  expect_equal(times[data$ID != 1], data$TIME[data$ID != 1])
})

test_that("CORE-DOSE-005 flags negative ADDL", {
  data <- make_multidose_nmpk()
  data$ADDL[data$EVID == 1][1] <- -2
  res <- check_dose_addl_ii(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-DOSE-005 skips without ADDL", {
  res <- check_dose_addl_ii(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "skip")
})

test_that("CORE-DOSE-006 flags an invalid negative RATE", {
  data <- make_iv_nmpk()
  data$RATE[data$EVID == 1][1] <- -5
  res <- check_dose_rate_dur(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-DOSE-006 skips without RATE/DUR", {
  res <- check_dose_rate_dur(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "skip")
})

test_that("CORE-DOSE-007 flags SS=1 on a non-dose record", {
  data <- make_multidose_nmpk()
  data$SS[data$EVID == 0][1] <- 1
  res <- check_dose_ss(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-DOSE-007 skips without SS", {
  res <- check_dose_ss(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "skip")
})

test_that("CORE-DOSE-007 validates the steady-state event and interval", {
  data <- tibble::tibble(
    EVID = c(1, 4, 1, 0, 1, 1, 1, 1),
    SS = c(1, 2, 3, 2, 2, 3, 4, 0),
    AMT = c(100, 100, 100, 0, 100, 100, 100, 100),
    II = c(12, 24, 24, 24, NA, 0, 24, 0),
    .rowid = 1:8
  )
  th <- default_thresholds()
  expect_equal(check_dose_ss(data, th)$flagged_records$.rowid, 4:7)
  data$II <- NULL
  expect_equal(check_dose_ss(data, th)$flagged_records$.rowid, 1:7)
})

test_that("steady-state constant input allows zero AMT and zero II together", {
  data <- tibble::tibble(
    EVID = c(1, 4, 1, 1, 1, 1, 1, 1),
    SS = c(1, 2, 1, 0, 1, 1, 1, 1),
    AMT = 0, RATE = c(10, -1, 0, 10, -2, 10, 10, 10),
    II = c(0, 0, 0, 0, 0, 12, 0, 0),
    ADDL = c(0, 0, 0, 0, 0, 0, 1, NA),
    .rowid = 1:8
  )
  th <- default_thresholds()
  expect_equal(check_dose_amt_validity(data, th)$flagged_records$.rowid, 4:7)
  expect_equal(check_dose_ss(data, th)$flagged_records$.rowid, 5:7)
  data$II <- NULL
  expect_equal(check_dose_amt_validity(data, th)$flagged_records$.rowid,
               c(4, 5, 7))
  expect_equal(check_dose_ss(data, th)$flagged_records$.rowid, c(5, 7))
})

test_that("CORE-DOSE-002 does not flag ordinary dose levels", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1] <- c(100, 100, 100, 100, 200, 50)
  res <- check_dose_distribution(data, default_thresholds())
  expect_equal(res$status, "pass")
  expect_equal(nrow(res$summary_table), 3L)
})

test_that("CORE-DOSE-006 rejects placeholder RATE and inconsistent DUR", {
  data <- make_iv_nmpk()
  data$RATE[data$ID == 1 & data$EVID == 1] <- -99
  data$DUR[data$ID == 2 & data$EVID == 1] <- 3 # the implied duration is 10
  res <- check_dose_rate_dur(data, default_thresholds())
  expect_setequal(
    res$flagged_records$issue,
    c("negative RATE other than -1 or -2", "AMT / RATE differs from DUR")
  )
})

test_that("CORE-DOSE-006 accepts RATE = -2 when no DUR column exists", {
  data <- make_iv_nmpk()
  data$DUR <- NULL
  data$RATE[data$EVID == 1] <- -2
  expect_equal(check_dose_rate_dur(data, default_thresholds())$status, "pass")
})

test_that("CORE-DOSE-005 flags ADDL on a non-dose record", {
  data <- make_multidose_nmpk()
  data$ADDL[2] <- 1
  data$II[2] <- 24
  expect_equal(check_dose_addl_ii(data, default_thresholds())$n_flagged, 1L)
})

test_that("CORE-DOSE-003 and -004 do not report a subject for a missing EVID", {
  data <- make_clean_nmpk()
  data$EVID[2] <- NA
  th <- default_thresholds()
  expect_equal(check_dose_obs_no_dose(data, th)$status, "pass")
  expect_equal(check_dose_dose_no_obs(data, th)$status, "pass")
})
