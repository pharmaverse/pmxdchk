test_that("group rules do not pool unrelated people or ambiguous dose times", {
  d <- study_data()
  pooled <- rbind(transform(d, STUDYID = "A"), transform(d, STUDYID = "B"))
  expect_equal(test_rule("min_samples", "4", data = pooled)$status, "review")
  split <- test_rule("min_samples", "4", data = pooled, group = "STUDYID")
  expect_equal(split$n_flagged, 2)
  d$PRE <- "N"
  d$PRE[4] <- "Y"
  d$ADDL[2] <- 1
  d$II[2] <- 12
  predose <- function(d) {
    test_rule("predose", "0;24", unit = "h", where = "PRE=Y", data = d)
  }
  expect_equal(predose(d)$status, "review")
  d$ADDL[2] <- 0
  d$EVID[5] <- 4
  expect_equal(predose(d)$status, "review")
  d$EVID[5] <- 1
  d$TIME[5] <- NA_real_
  expect_equal(predose(d)$status, "review")
})

test_that("invalid schedules and units cannot silently pass", {
  d <- study_data()
  d$II[2] <- 24
  d$ADDL[2] <- 1
  d$TIME[2] <- NA_real_
  d$EVID[5] <- 0
  expect_equal(
    test_rule("interval", "24", unit = "h", data = d)$status, "review"
  )
  expect_error(
    test_rule("dose", "100", unit = "mg", units = c("mg")),
    "Invalid units"
  )
  d <- study_data()
  d$TIME <- NA_real_
  expect_equal(
    test_rule("interval", "24", unit = "h", data = d)$status, "skip"
  )
})

test_that("a filtered rule does not report a match for malformed source data", {
  d <- study_data()
  d$ID[1] <- NA_real_
  expect_equal(test_rule("min_samples", "1", data = d)$status, "review")
  x <- data.frame(SEQ = 1:6, DOSE = "bad")
  result <- test_rule(
    "source_match", "DOSE", "AMT", group = "ROW=SEQ",
    source = x, tolerance = 0.1
  )
  expect_equal(result$n_review, 6)
  x$DOSE <- NULL
  result <- test_rule(
    "source_match", "DOSE", "AMT", group = "ROW=SEQ", source = x
  )
  expect_equal(result$status, "skip")
})

test_that("each published template detects a discrepancy and a match", {
  data <- study_data()
  attr(data$WT, "label") <- "Weight"
  findings <- pmxdchk::run_nmpk_checks(data)
  original <- serialize(findings, NULL)
  source <- data.frame(SEQ = data$ROW, ARMCD = data$ARM, BAD = "B")
  pair <- function(kind, yes, no, ..., argument = "values") {
    run <- function(value) {
      args <- list(kind = kind, ..., findings = findings, source = source)
      args[[argument]] <- value
      do.call(test_rule, args)
    }
    a <- run(yes)
    b <- run(no)
    expect_identical(a$status, "pass", info = paste(kind, a$reason))
    expect_identical(b$status, "flag", info = paste(kind, b$reason))
    expect_equal(nrow(attr(a, "details")), 0)
    expect_gt(b$n_flagged, 0)
    expect_true(all(attr(b, "details")$rule_id == "R001"))
    kind
  }
  kinds <- c(
    pair("study_type", "IV;Multiple Dose", "Single Dose"),
    pair("steady_state", "0;1", "1"),
    pair("occasion", "1;2", "1"),
    pair("period_time", "24;26", "24;24", unit = "h", where = "PERIOD=2"),
    pair("min_samples", "3", "4"),
    pair("change", "0.25;24", "0.10;24", field = "WT", unit = "h"),
    pair("concentration", "3;12", "0;10", unit = "ng/mL"),
    pair("assay_limit", "1", "2", unit = "ng/mL"),
    pair("required", "AMT", "ABSENT", argument = "field"),
    pair("type", "numeric", "logical", field = "EVID"),
    pair("length", "2", "1", field = "UNIT"),
    pair("metadata", "label;Weight", "label;Mass", field = "WT"),
    pair("position", "1", "2", field = "ID"),
    pair("codes", "A", "B", field = "ARM"),
    pair("key", "ID;ROW", "ID", argument = "group"),
    pair("dose", "100", "10", unit = "mg"),
    pair("interval", "24", "12", unit = "h"),
    pair("duration", "2", "1", unit = "h"),
    pair("sample_window", "0;0.25;0", "0;0.1;0", unit = "h"),
    pair("predose", "0;0.25", "0;0.1", unit = "h", where = "PRE=Y"),
    pair("washout", "24", "48", unit = "h"),
    pair("blq", "HALF_LLOQ", "NA"),
    pair("exclusion", "1", "0", where = "BLQ=1"),
    pair("imputation", "0.5", "0", field = "DV", where = "BLQ=1"),
    pair("compartment", "2", "3", where = "EVID=0"),
    pair("eligibility", "40;80", "60;65", field = "WT", unit = "kg"),
    pair("baseline", "RAW;-1;0", "RAW;0;2", field = "WTBL", unit = "h"),
    pair("locf", "RAW;48", "WTBL;48", field = "WT", unit = "h"),
    pair("unit_code", "mg", "g", field = "UNIT"),
    pair("design", "A", "C", field = "ARM"),
    pair("source_match", "ARMCD", "BAD", field = "ARM", group = "ROW=SEQ")
  )
  expect_setequal(kinds, study_rule_catalogue()$kind)
  expect_identical(serialize(findings, NULL), original)
})

test_that("approval binds an unchanged excerpt, reviewer and rule set", {
  doc <- study_example()
  p <- extract_study_rules(doc, ai_mock())
  expect_equal(nrow(p), 8)
  expect_equal(attr(p, "unresolved"), 9)
  expect_error(confirm_study_rules(p, integer(), "QA", doc), "Select")
  expect_error(confirm_study_rules(p, 1, "  ", doc), "reviewer")
  expect_error(confirm_study_rules(p, 1, "QA", doc[1:8, ]), "changed")
  expect_error(confirm_study_rules(p, 1, "QA", "Different"), "quote")
  approved <- confirm_study_rules(p, c(2, 3), "QA", doc)
  expect_equal(approved$rules$reviewer, c("QA", "QA"))
  expect_equal(approved$rules$line, 2:3)
  expect_error(run_enhanced_checks(NULL, p), "confirm")
  approved$rules$values[1] <- "1;0;3"
  expect_error(run_enhanced_checks(NULL, approved), "confirm")
})

test_that("missing units, scope, fields and inferred inputs do not pass", {
  d <- study_data()
  d$MDV <- NULL
  expect_equal(test_rule("dose", "100", unit = "g")$status, "review")
  expect_equal(test_rule("required", field = "MDV", data = d)$status, "review")
  expect_equal(test_rule("min_samples", "1", data = d)$status, "review")
  expect_equal(test_rule("codes", "A", "ARM", where = "GRP=2")$status, "skip")
  expect_equal(test_rule("codes", "A", "ARM", where = "ARM=B")$status, "skip")
  expect_equal(test_rule("metadata", "label;X", "ROW")$status, "review")
  expect_equal(test_rule("predose", "0;1", unit = "h")$status, "review")
  expect_equal(test_rule("sample_window", "7;1;1", unit = "h")$status, "review")
  expect_equal(
    test_rule("washout", "7", unit = "h", group = "PERIOD")$status,
    "review"
  )
})

test_that("dose sequences account for repeats and resets within subject", {
  d <- study_data()
  d$ADDL[2] <- 1
  d$II[2] <- 12
  expect_equal(test_rule("interval", "12", unit = "h", data = d)$status, "pass")
  expect_equal(test_rule("washout", "20", unit = "h", data = d)$status, "flag")
  d$II[2] <- 0
  expect_equal(
    test_rule("interval", "12", unit = "h", data = d)$status, "review"
  )
  d <- study_data()
  d$EVID[4] <- 3
  expect_equal(test_rule("interval", "12", unit = "h", data = d)$status, "skip")
  d$ID[4] <- 2
  expect_equal(test_rule("interval", "12", unit = "h", data = d)$status, "flag")
  d$RATE[2] <- 100
  expect_equal(test_rule("duration", "2", unit = "h", data = d)$status, "flag")
})

test_that("subjects without a planned nominal sample cannot pass unnoticed", {
  d <- study_data()
  x <- rbind(d, transform(d[-3, ], ID = 2))
  r <- test_rule("sample_window", "1;0;0", unit = "h", data = x, group = "ID")
  expect_equal(r$status, "review")
  expect_equal(r$n_assessed, 1)
  expect_equal(r$n_review, 1)
  expect_match(attr(r, "details")$reason[1], "nominal")
})

test_that("source matching preserves unmatched and ambiguous keys", {
  source <- data.frame(SEQ = c(1, 1, 2, 8), GRP = c("A", "A", "B", "A"))
  rule <- function(s = NULL) {
    test_rule("source_match", "GRP", "ARM", group = "ROW=SEQ", source = s)
  }
  expect_equal(rule()$status, "skip")
  r <- rule(source)
  expect_equal(r$n_review, 1)
  expect_equal(r$n_flagged, 6)
  details <- attr(r, "details")
  expect_true(is.na(details$source_row[details$status == "review"]))
  expect_true(is.na(details$dataset_row[details$source_row %in% 4]))
})

test_that("rule grammar rejects malformed or executable expressions", {
  make <- function(...) propose_study_rule("Plan", 1, ...)
  expect_error(make("system", "test"), "Unknown")
  expect_error(make("dose", "1", unit = "mg", field = "DV"), "target")
  expect_error(make("dose", "x", unit = "mg"), "numeric")
  expect_error(make("dose", "1"), "unit")
  expect_error(make("min_samples", "2.5"), "integer")
  expect_error(make("codes", "1", "ID", where = "print(ID)=1"), "field")
  expect_error(make("codes", "1", "ID", where = "ARM=A;"), "pair")
  expect_error(make("codes", "1", "ID", where = "ARM=A="), "pair")
  expect_error(make("source_match", "DV", "DV", group = "ID=X;SEQ=X"), "key")
  expect_error(make("period_time", "5;4", unit = "h"), "bounds")
  expect_error(make("predose", "-1;0", unit = "h"), "bounds")
  expect_error(make("locf", "WT;1", "WT", unit = "h"), "source")
  expect_error(make("required", field = "ID", quote = "Else"), "quote")
})
