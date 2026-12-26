test_that("CORE-INT-001 skips without STUDYID", {
  res <- check_int_id_uniqueness(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "skip")
})

test_that("CORE-INT-001 flags an ID appearing in multiple studies", {
  data <- make_integrated_nmpk()
  extra <- data[data$ID == 1, ][1, ]
  extra$STUDYID <- "S2"
  data <- dplyr::bind_rows(data, extra)
  res <- check_int_id_uniqueness(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-INT-002 flags divergent cross-study coding", {
  data <- make_integrated_nmpk()
  data$SEX <- ifelse(data$STUDYID == "S1", "M", "1")
  res <- check_int_categorical(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("missing study identifiers do not create a second study", {
  data <- make_integrated_nmpk()
  data$STUDYID <- "A"
  data$STUDYID[2:3] <- c(NA, "  ")
  types <- infer_study_type(data)
  expect_false(types$applicable[types$study_type == "Integrated"])
  th <- default_thresholds()
  expect_equal(check_int_id_uniqueness(data, th)$status, "pass")
  expect_equal(check_int_categorical(data, th)$status, "skip")
  expect_equal(check_int_numeric(data, th)$status, "skip")
})

test_that("only comparable cross-study groups are assessed", {
  data <- bench_pooled()
  data$ANALYTE <- ifelse(data$STUDYID == "STUDY-B", "drug", "metabolite")
  data$DV[data$STUDYID == "STUDY-B"] <- data$DV[data$STUDYID == "STUDY-B"] * 100
  res <- check_int_numeric(data, default_thresholds())
  expect_false("DV/AMT" %in% res$summary_table$variable)
  expect_no_warning(
    check_int_numeric(make_integrated_nmpk(), default_thresholds())
  )
})

test_that("CORE-INT-003 passes when study medians are comparable", {
  res <- check_int_numeric(make_integrated_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-INT-003 skips with a single study", {
  data <- make_integrated_nmpk()
  data$STUDYID <- "S1"
  expect_equal(check_int_numeric(data, default_thresholds())$status, "skip")
})

test_that("CORE-INT-001 flags an ID shared by two USUBJIDs", {
  data <- make_multidose_nmpk()
  data$USUBJID <- paste0("S1-", data$ID)
  expect_equal(
    check_int_id_uniqueness(data, default_thresholds())$status, "pass"
  )
  data$USUBJID[data$ID == 2] <- "S2-1"
  data$ID[data$ID == 2] <- 1
  res <- check_int_id_uniqueness(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$subject_list$ID, "1")
})

test_that("CORE-INT-001 flags a USUBJID split across two IDs", {
  data <- make_multidose_nmpk()
  data$USUBJID <- paste0("S1-", pmin(data$ID, 5)) # IDs 5 and 6 share one
  res <- check_int_id_uniqueness(data, default_thresholds())
  expect_setequal(res$subject_list$ID, c("5", "6"))
})

test_that("CORE-INT-003 flags a study-level numeric outlier", {
  data <- make_integrated_nmpk()
  data$STUDYID <- rep(c("A", "B", "C"), length.out = nrow(data))
  data$WT[data$STUDYID == "C"] <- data$WT[data$STUDYID == "C"] * 1000
  res <- check_int_numeric(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-INT-003 compares dose-normalized values at shared times", {
  data <- bench_pooled()
  second <- data$STUDYID == "STUDY-B"
  data$DV[second] <- data$DV[second] * 10
  data$AMT[second] <- data$AMT[second] * 10
  th <- default_thresholds()
  expect_equal(check_int_numeric(data, th)$status, "pass")

  data$DV[second] <- data$DV[second] * 1000
  result <- check_int_numeric(data, th)
  expect_equal(result$status, "flag")
  tab <- result$summary_table
  expect_equal(unique(tab$variable[tab$flagged]), "DV/AMT")
  expect_equal(result$n_flagged, 1L)

  data$TIME[second & data$EVID == 0] <- data$TIME[second & data$EVID == 0] + 500
  expect_equal(check_int_numeric(data, th)$status, "pass")
  data$NTIME <- rep(bench_rich(1)$TIME, 30)
  data$TIME <- data$NTIME + ifelse(second & data$EVID == 0, 0.001, 0)
  expect_equal(check_int_numeric(data, th)$status, "flag")
  data$DVID <- ifelse(second, 2, 1)
  expect_equal(check_int_numeric(data, th)$status, "pass")
})

test_that("cross-study comparisons need subjects and quantifiable samples", {
  data <- bench_pooled()
  second <- data$STUDYID == "STUDY-B"
  data$DV[second] <- data$DV[second] * 1000
  data$BLQ <- as.integer(data$ID > 19)
  th <- default_thresholds()
  expect_equal(check_int_numeric(data, th)$status, "pass")
  th$outlier_min_n <- 4
  expect_equal(check_int_numeric(data, th)$status, "flag")
  data$BLQ <- NULL
  data$STUDYID[1:165] <- NA
  expect_equal(check_int_numeric(data, th)$status, "skip")
})
