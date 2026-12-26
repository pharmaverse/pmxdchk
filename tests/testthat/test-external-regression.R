paired_events <- function() {
  data.frame(
    ID = 1, EVID = c(1, 1, 0, 0, 0, 0), MDV = c(1, 1, 0, 0, 0, 0),
    TIME = c(0, 0, 1, 1, 9, 9), AMT = c(200, 100, 0, 0, 0, 0),
    DV = c(0, 0, 20, 5, 22, 6), CMT = c(1, 3, 1, 3, 1, 3),
    ADDL = c(2, 1, 0, 0, 0, 0), II = c(8, 12, 0, 0, 0, 0)
  )
}

result_for <- function(x, id, ...) {
  attr(run_nmpk_checks(x, ...), "results")[[paste0("CORE-", id)]]
}

test_that("paired products use separate histories in both dose orders", {
  x <- paired_events()
  for (z in list(x, x[c(2, 1, 3:6), ])) {
    s <- since_dose(z)
    expect_equal(s$amount[3:6], c(200, 100, 200, 100))
    expect_equal(s$time[3:6], c(1, 1, 1, 9))
    expect_equal(s$first[3:6], c(TRUE, TRUE, FALSE, TRUE))
    expect_true("Multi-analyte" %in% attr(run_nmpk_checks(z), "study_type"))
  }
  x$CMT <- c(1, 1, 2, 3, 2, 3)
  x$PRODUCT <- rep(c("A", "B"), 3)
  mapped <- prepare_dataset(x, c(DRUGID = "PRODUCT"))$data
  expect_equal(since_dose(mapped)$amount[3:6], c(200, 100, 200, 100))
  expect_true("Multi-analyte" %in% attr(run_nmpk_checks(mapped), "study_type"))
})

test_that("compartments alone need not identify products", {
  x <- paired_events()[-2, ]
  x$CMT <- c(1, 2, 3, 2, 3)
  expect_false("Multi-analyte" %in% attr(run_nmpk_checks(x), "study_type"))
  expect_equal(since_dose(x)$amount, rep(200, 5))
  x <- paired_events()
  x$CMT <- c(1, 2, 3, 4, 3, 4)
  expect_true(all(is.na(since_dose(x)$amount[3:6])))
  expect_match(result_for(x, "OBS-005")$message, "DRUGID")
  expect_equal(result_for(x, "OBS-004")$status, "skip")
  x <- paired_events()
  x$DRUGID <- c("x", "y", "z", NA, "x", "y")
  expect_true(all(is.na(since_dose(x)$amount[3:4])))
  expect_equal(since_dose(x)$amount[5:6], c(200, 100))
})

test_that("plot colours use each product's first dose in either order", {
  x <- paired_events()
  for (z in list(x, x[c(2, 1, 3:6), ])) {
    p <- plot_population_profile(z, color_by = "dose")
    expect_equal(p$data$color, c("200", "100", "200", "100"))
  }
})

test_that("two routes with a single measured endpoint can share a clock", {
  x <- Filter(function(z) z$id == "two-routes", benchmark_cases())[[1]]$data
  x$TAD <- x$TIME
  for (z in list(x, x[order(x$ID, x$TIME, -x$CMT), ])) {
    s <- since_dose(z)
    obs <- z$EVID == 0
    expect_equal(s$time[obs], z$TIME[obs])
    expect_true(all(is.na(s$amount[obs])))
    f <- attr(run_nmpk_checks(z), "results")
    expect_equal(f[["CORE-OBS-004"]]$status, "pass")
    expect_equal(f[["CORE-OBS-005"]]$status, "pass")
    expect_match(f[["CORE-OBS-005"]]$message, "no unique dose amount")
    expect_equal(f[["CORE-TIME-005"]]$status, "pass")
    p <- plot_population_profile(z, color_by = "dose")
    expect_equal(unique(p$data$color), "multiple inputs")
  }
  y <- rbind(transform(x, STUDYID = "A"), transform(x, STUDYID = "B"))
  expect_null(study_concentrations(y, default_thresholds()))
  x$ADDL <- ifelse(x$CMT == 1, 1, 0)
  x$II <- ifelse(x$CMT == 1, 8, 0)
  expect_true(all(is.na(since_dose(x)$time[x$EVID == 0])))
})

test_that("TAD is relative to the applicable start, not nominal time", {
  x <- paired_events()
  x$TAD <- c(0, 0, 1, 1, 1, 9)
  expect_equal(result_for(x, "TIME-005")$status, "pass")
  x$TAD[5:6] <- c(1.01, 1)
  z <- result_for(x, "TIME-005")
  expect_equal(z$flagged_records$.rowid, 6)
  expect_equal(z$flagged_records$expected_tad, 9)
  expect_equal(z$flagged_records$tad_difference, -8)
  z <- result_for(x, "TIME-005", thresholds = list(tad_tolerance = 0))
  expect_equal(z$flagged_records$.rowid, 5:6)
  x$TAD <- NA_real_
  expect_equal(result_for(x, "TIME-005")$status, "skip")
})

test_that("TAD respects ties, resets, control rows, and infusion start", {
  x <- data.frame(
    ID = 1, TIME = c(0, 0, 4, 4, 4, 0, 2, 0, 3),
    EVID = c(0, 1, 0, 1, 0, 3, 0, 4, 0), MDV = c(0, 1, 0, 1, 0, 1, 0, 1, 0),
    AMT = c(0, 20, 0, 30, 0, 0, 0, 10, 0), DV = c(1, 0, 2, 0, 3, 0, 2, 0, 4),
    RATE = c(0, 10, 0, 30, 0, 0, 0, 0, 0),
    TAD = c(10, 11, 4, 12, 0, 11, 9, 0, 3)
  )
  expect_equal(result_for(x, "TIME-005")$status, "pass")
  x$TAD[3] <- 2
  expect_equal(result_for(x, "TIME-005")$flagged_records$.rowid, 3)
})

test_that("only an explicit dose reference activates the amount comparison", {
  x <- paired_events()
  x$DOS <- c(200, 100, 0, 0, 0, 0)
  expect_equal(result_for(x, "DOSE-008")$status, "skip")
  map <- c(PLANAMT = "DOS")
  expect_equal(result_for(x, "DOSE-008", mapping = map)$status, "pass")
  x$AMT[1] <- 20000
  x$DOS[3] <- 4
  r <- result_for(x, "DOSE-008", mapping = map)
  expect_equal(r$flagged_records$.rowid, 1)
  x$DOS <- NA_real_
  expect_equal(result_for(x, "DOSE-008", mapping = map)$status, "skip")
})

test_that("report evidence includes the matched input and the product", {
  x <- paired_events()
  x$DRUGID <- c("A", "B")
  x$TAD <- c(0, 0, 1, 1, 1, 1)
  x$PLANAMT <- c(100, 100, 0, 0, 0, 0)
  f <- run_nmpk_checks(x)
  r <- attr(f, "results")
  td <- as.character(report_finding(r[["CORE-TIME-005"]], NULL, 10))
  amt <- as.character(report_finding(r[["CORE-DOSE-008"]], NULL, 10))
  expect_match(td, "<th>TAD</th>", fixed = TRUE)
  expect_match(td, "<th>DRUGID</th>", fixed = TRUE)
  expect_match(amt, "<th>PLANAMT</th>", fixed = TRUE)
  expect_match(amt, "<th>DRUGID</th>", fixed = TRUE)
  expect_true(all(c("DRUGID", "TAD", "PLANAMT") %in% review_columns()))
})

test_that("only non-observation grid collisions can lower duplicate severity", {
  x <- paired_events()
  grid <- x[rep(3, 2), ]
  grid$EVID <- 2
  grid$MDV <- 1
  grid$DV <- 0
  z <- rbind(x, grid)
  z$NUM <- seq_len(nrow(z))
  r <- result_for(z, "STRUCT-005")
  expect_equal(r$severity, "Medium")
  expect_equal(r$flagged_records$.rowid, 7:8)
  expect_equal(r$flagged_records$review_priority, rep("Medium", 2))
  r <- result_for(rbind(z, z[3, ]), "STRUCT-005")
  expect_equal(r$severity, "High")
  expect_equal(
    r$flagged_records$review_priority, c("High", "Medium", "Medium", "High")
  )
  z$CMT[7:8] <- -1
  expect_equal(result_for(z, "STRUCT-005")$severity, "High")
  z$CMT[7:8] <- 1
  z$WT <- c(rep(70, 7), 85)
  expect_equal(result_for(z, "STRUCT-005")$severity, "High")
})

test_that("bounded concentration review is optional, separate and traceable", {
  x <- data.frame(
    ID = rep(1:9, each = 2), TIME = c(0, 1), EVID = c(1, 0), MDV = c(1, 0),
    AMT = c(10, 0), DV = 0
  )
  x$DV[x$EVID == 0] <- exp(c(-1, -1, -1, 0, 0, 1, 1, 6, 10))
  opt <- list(review_nmad = 3)
  expect_equal(result_for(x, "OBS-007")$status, "skip")
  expect_equal(result_for(x, "OBS-005")$flagged_records$.rowid, 18)
  review <- result_for(x, "OBS-007", thresholds = opt)
  expect_equal(review$flagged_records$.rowid, 16)
  expect_equal(review$severity, "Medium")
  expect_equal(review$flagged_records$group_subjects, 9)
  expect_equal(review$flagged_records$group_records, 9)
  primary <- result_for(x, "OBS-005", thresholds = opt)
  expect_equal(primary$flagged_records$.rowid, 18)
  equal <- result_for(x, "OBS-007", thresholds = list(review_nmad = 5))
  expect_equal(equal$status, "skip")
  x$TIME[2] <- 64
  expect_match(result_for(x, "OBS-005")$message, "1.*small group")
})
