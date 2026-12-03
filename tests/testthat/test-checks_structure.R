test_that("CORE-STRUCT-001 passes when all core variables are present", {
  res <- check_struct_core_variables(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-STRUCT-001 flags missing core variables", {
  data <- make_clean_nmpk()[, c("ID", "TIME", "EVID", "MDV", "DV")]
  res <- check_struct_core_variables(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 1L)
  expect_equal(res$summary_table$variable, "AMT")
})

test_that("CORE-STRUCT-005 passes on unique keys", {
  res <- check_struct_duplicate_records(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-STRUCT-005 flags duplicate keys", {
  res <- check_struct_duplicate_records(
    make_duplicate_nmpk(), default_thresholds()
  )
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 2L)
  expect_s3_class(res$flagged_records, "tbl_df")
})

test_that("CORE-STRUCT-002 flags non-numeric values in numeric variables", {
  data <- make_clean_nmpk()
  data$DV <- as.character(data$DV)
  data$DV[3] <- "BLQ"
  res <- check_struct_numeric_parsable(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$summary_table$variable, "DV")
})

test_that("CORE-STRUCT-003 flags invalid EVID", {
  data <- make_clean_nmpk()
  data$EVID[2] <- 9
  res <- check_struct_evid_validity(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 1L)
})

test_that("CORE-STRUCT-004 reports record counts", {
  res <- check_struct_record_counts(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
  counts <- res$summary_table
  expect_equal(counts$value[counts$metric == "subjects"], 2L)
})

test_that("CORE-STRUCT-006 summarizes missingness and ignores .rowid", {
  data <- make_clean_nmpk()
  data$DV[1] <- NA
  data$.rowid <- seq_len(nrow(data))
  res <- check_struct_missingness(data, default_thresholds())
  expect_equal(res$status, "pass")
  expect_false(".rowid" %in% res$summary_table$variable)
  expect_true("DV" %in% res$summary_table$variable)
})

test_that("CORE-STRUCT-006 flags only unexpected missingness", {
  data <- make_clean_nmpk()
  data$AMT[data$EVID == 0] <- NA # expected: AMT on observations
  expect_equal(
    check_struct_missingness(data, default_thresholds())$status, "pass"
  )
  data$AMT[1] <- NA # unexpected: AMT on a dose record
  res <- check_struct_missingness(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(
    res$summary_table$event_type[res$summary_table$unexpected], "dose"
  )
})

test_that("CORE-STRUCT-005 separates exact duplicates from conflicts", {
  data <- make_duplicate_nmpk()
  res <- check_struct_duplicate_records(data, default_thresholds())
  expect_setequal(res$flagged_records$duplicate_type, "exact duplicate row")
  data$DV[nrow(data)] <- 99
  res <- check_struct_duplicate_records(data, default_thresholds())
  expect_setequal(
    res$flagged_records$duplicate_type, "same key, different values"
  )
})

test_that("CORE-STRUCT-002 flags a character ID", {
  data <- make_clean_nmpk()
  data$ID <- paste0("STUDY-", data$ID)
  res <- check_struct_numeric_parsable(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$summary_table$variable, "ID")
})

test_that("CORE-STRUCT-003 flags a missing EVID", {
  data <- make_clean_nmpk()
  data$EVID[2] <- NA
  res <- check_struct_evid_validity(data, default_thresholds())
  expect_equal(res$n_flagged, 1L)
})

test_that("CORE-STRUCT-007 skips without EVID=4 records", {
  res <- check_struct_evid4_uniqueness(
    make_multidose_nmpk(), default_thresholds()
  )
  expect_equal(res$status, "skip")
})

test_that("CORE-STRUCT-007 flags multiple resets within a subject-period", {
  data <- make_multidose_nmpk()
  reset <- data[data$ID == 1 & data$EVID == 1, ][1, ]
  reset$EVID <- 4
  data <- dplyr::bind_rows(data, reset, reset) # two EVID=4 for ID 1, OCC 1
  res <- check_struct_evid4_uniqueness(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-STRUCT-008 passes when each subject is one block of records", {
  data <- make_clean_nmpk()
  data$ID[3] <- NA # a missing ID does not split the block
  res <- check_struct_id_contiguous(data, default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-STRUCT-008 flags a subject whose records are split", {
  data <- make_clean_nmpk()
  later <- data[data$ID == 1, ]
  later$TIME <- later$TIME + 24
  data <- dplyr::bind_rows(data, later) # ID 1, ID 2, ID 1 again
  findings <- run_nmpk_checks(data)
  res <- attr(findings, "results")[["CORE-STRUCT-008"]]
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 1L)
  expect_equal(res$subject_list$ID, 1)
  expect_equal(res$subject_list$n_blocks, 2L)
  expect_equal(res$flagged_records$.rowid, 9L)
})
