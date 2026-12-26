test_that("review evidence counts overlap without sending identifiable data", {
  data <- make_duplicate_nmpk()
  data$ID <- paste0("private-id-", data$ID)
  data$PRIVATE_NOTE <- "private-value"
  f <- run_nmpk_checks(data, dataset = "private-file.csv")
  id <- "CORE-STRUCT-005"
  attr(f, "results")[[id]]$message <- "private-message"
  attr(f, "results")[[id]]$guidance <- "private-guidance"
  attr(f, "results")[[id]]$title <- "private-title"
  before <- serialize(f, NULL)
  e <- review_evidence(f, id)
  expect_named(e, c(
    "version", "scope", "check_id", "title", "severity", "rule", "guidance",
    "n_flagged", "unit", "related"
  ))
  expect_identical(e$scope, "summary")
  expect_identical(e$n_flagged, 2L)
  expect_named(e$related, c("check_id", "shared_rows", "shared_ids"))
  expect_false(id %in% e$related$check_id)
  hit <- which(e$related$check_id == "CORE-STRUCT-008")
  expect_equal(e$related$shared_rows[hit], 1L)
  expect_equal(e$related$shared_ids[hit], 1L)
  payload <- capture.output(dput(e))
  expect_false(any(grepl("private", payload, ignore.case = TRUE)))
  expect_identical(serialize(f, NULL), before)
})

test_that("duplicate evidence uses the resolved priority and never free text", {
  grid <- Filter(function(x) {
    x$id == "grid-event-pair"
  }, cases_external_review())[[1]]
  f <- run_benchmark_case(grid)
  id <- "CORE-STRUCT-005"
  expect_identical(review_evidence(f, id)$severity, "Medium")
  attr(f, "results")[[id]]$severity <- "private-value"
  expect_identical(review_evidence(f, id)$severity, "High")
})

test_that("shared IDs are not evidence of shared records", {
  f <- run_nmpk_checks(pmxdchk::adppk_corrupted)
  related <- review_evidence(f, "CORE-DOSE-001")$related
  expect_equal(related$check_id[1], "CORE-DOSE-007")
  expect_equal(related$shared_rows[1], 1L)
  other <- which(related$check_id == "CORE-DOSE-002")
  expect_equal(related$shared_rows[other], 0L)
  expect_equal(related$shared_ids[other], 1L)
  empty <- review_evidence(f, "CORE-STRUCT-006")
  expect_identical(empty$unit, "variable")
  expect_equal(nrow(empty$related), 0L)
})

test_that("only a single known flag with an intact result can be reviewed", {
  f <- run_nmpk_checks(make_duplicate_nmpk())
  id <- "CORE-STRUCT-005"
  for (bad in list(NULL, NA_character_, c(id, id), "unknown", "CORE-TIME-003",
                   "CORE-STRUCT-001", "CORE-STUDYTYPE-001")) {
    expect_error(review_evidence(f, bad), "flagged check")
  }
  attr(f, "results")[[id]]$status <- "error"
  expect_error(review_evidence(f, id), "flagged check")
  attr(f, "results") <- NULL
  expect_error(review_evidence(f, id), "flagged check")
})
