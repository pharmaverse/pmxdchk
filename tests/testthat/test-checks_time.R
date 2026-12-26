test_that("CORE-TIME-001 passes on ordered TIME", {
  res <- check_time_nondecreasing(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("time checks skip an entirely unusable clock", {
  data <- make_clean_nmpk()
  data$TIME <- "not numeric"
  data$OCC <- 1
  findings <- run_nmpk_checks(data)
  status <- stats::setNames(findings$status, findings$check_id)
  expect_equal(status[["CORE-STRUCT-002"]], "flag")
  expect_true(all(status[startsWith(names(status), "CORE-TIME-")] == "skip"))
  expect_equal(status[["CORE-OCC-001"]], "skip")
  expect_equal(status[["CORE-STRUCT-005"]], "skip")
  expect_equal(status[["CORE-DOSE-001"]], "pass")
})

test_that("invalid times do not hide a decrease or create phantom rows", {
  data <- make_clean_nmpk()
  data$TIME[2:4] <- c(6, NA, 4)
  result <- check_time_nondecreasing(data, default_thresholds())
  expect_equal(result$n_flagged, 1L)
  expect_equal(result$flagged_records$TIME, 4)
  data$EVID[3] <- 3
  reset <- check_time_nondecreasing(data, default_thresholds())
  expect_equal(reset$status, "pass")
})

test_that("a crossover can use PERIOD instead of OCC", {
  data <- bench_crossover(4)
  names(data)[names(data) == "OCC"] <- "PERIOD"
  findings <- run_nmpk_checks(data)
  expect_length(findings$check_id[findings$status == "flag"], 0L)
  data$EVID[data$EVID == 4] <- 1
  findings <- run_nmpk_checks(data)
  expect_equal(findings$check_id[findings$status == "flag"], "CORE-OCC-001")
  data$TIME[3] <- data$TIME[2]
  expect_equal(check_struct_duplicate_records(data, list())$n_flagged, 2L)
})

test_that("CORE-TIME-001 flags a decreasing TIME within a subject", {
  data <- make_clean_nmpk()
  data$TIME[3] <- 0.5 # subject 1: 0, 1, 0.5, 4 -> decrease at row 3
  res <- check_time_nondecreasing(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 1L)
})

test_that("CORE-TIME-001 evaluates per subject, not across subjects", {
  # subject 2 starting at TIME 0 after subject 1 ended at 4 is not a decrease
  res <- check_time_nondecreasing(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-TIME-002 flags duplicate doses at the same subject-time", {
  data <- make_clean_nmpk()
  extra <- data[data$EVID == 1, ][1, ]
  data <- dplyr::bind_rows(data, extra) # second dose for subject 1 at TIME 0
  res <- check_time_same_time_events(data, default_thresholds())
  expect_equal(res$status, "flag")
})

test_that("CORE-TIME-003 flags negative TIME on a dose record", {
  data <- make_clean_nmpk()
  data$TIME[1] <- -0.5 # row 1 is a dose record
  res <- check_time_negative(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$n_flagged, 1L)
})

test_that("CORE-TIME-003 treats negative predose obs as descriptive", {
  data <- make_clean_nmpk()
  data$TIME[2] <- -0.5 # row 2 is an observation
  res <- check_time_negative(data, default_thresholds())
  expect_equal(res$status, "pass")
  expect_equal(res$summary_table$assessment, "predose (expected)")
})

test_that("CORE-TIME-003 uses VISIT to confirm a predose sample", {
  data <- make_clean_nmpk()
  data$TIME[2] <- -0.5
  data$VISIT <- "Day 1"
  expect_equal(check_time_negative(data, default_thresholds())$status, "pass")
  data$VISIT[2] <- "Day 8"
  res <- check_time_negative(data, default_thresholds())
  expect_equal(res$status, "flag")
  expect_equal(res$flagged_records$issue, "not at the first-dose visit")
})

test_that("CORE-TIME-003 runs with VISIT but without ID", {
  data <- make_clean_nmpk()
  data$TIME[2] <- -0.5
  data$VISIT <- "Day 1"
  data$ID <- NULL
  expect_no_warning(res <- check_time_negative(data, default_thresholds()))
  expect_equal(res$status, "pass")
})

test_that("CORE-TIME-001 allows TIME to restart on a reset record", {
  data <- dplyr::bind_rows(make_clean_nmpk(), make_clean_nmpk())
  data <- data[order(data$ID), ]
  expect_equal(
    check_time_nondecreasing(data, default_thresholds())$status, "flag"
  )
  data$EVID[data$EVID == 1][c(2, 4)] <- 4
  expect_equal(
    check_time_nondecreasing(data, default_thresholds())$status, "pass"
  )
})

test_that("CORE-TIME-004 ignores a deviation shared by a nominal time point", {
  data <- make_multidose_nmpk()
  data$TIME[data$NTIME == 0.5] <- 0.75 # every subject sampled late
  res <- check_time_actual_nominal(data, default_thresholds())
  expect_equal(res$status, "pass")
})

test_that("CORE-TIME-004 skips without nominal time", {
  res <- check_time_actual_nominal(make_clean_nmpk(), default_thresholds())
  expect_equal(res$status, "skip")
})

test_that("CORE-TIME-004 flags an actual-nominal outlier", {
  data <- make_multidose_nmpk()
  data$TIME[data$EVID == 0][1] <- data$NTIME[data$EVID == 0][1] + 100
  res <- check_time_actual_nominal(data, default_thresholds())
  expect_equal(res$status, "flag")
})
