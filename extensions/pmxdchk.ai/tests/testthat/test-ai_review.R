test_that("the package offers an explicit summary-only offline mock", {
  f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
  before <- serialize(f, NULL)
  p <- ai_mock()
  expect_s3_class(p, "pmxdchk_assistant")
  expect_s3_class(pmxdchk::run_app(assistant = p), "shiny.appobj")
  id <- "CORE-DOSE-001"
  e <- build_ai_evidence(f, id)
  expect_identical(e, pmxdchk::review_evidence(f, id))
  a <- ai_review(f, p, id)
  expect_identical(p$review(e), a)
  expect_match(a$explanation, "1 record")
  expect_match(a$explanation, "CORE-DOSE-007")
  expect_match(a$draft_query, "administered amount")
  expect_identical(ai_review(f, p, id, "related"), e$related)
  expect_identical(ai_review(f, p, id, "draft_query"), a$draft_query)
  expect_identical(serialize(f, NULL), before)
})

test_that("reason codes distinguish flags without exposing raw details", {
  base <- transform(
    study_data(), NOTE = "private text", RATE = 0, DUR = 0, SS = 0
  )
  reason <- function(d, id) {
    f <- pmxdchk::run_nmpk_checks(d)
    e <- build_ai_evidence(f, id)
    expect_no_match(json_text(e), "private text|NOTE|rowid|USUBJID")
    e$observed_rule_branch
  }
  ss <- "CORE-DOSE-007"
  expect_equal(
    reason(transform(base, SS = c(0, 9, 0, 0, 0, 0)), ss),
    "SS_outside_allowed_codes"
  )
  expect_equal(
    reason(transform(base, SS = c(0, 1, 0, 0, 0, 0)), ss),
    "SS_requires_positive_II"
  )
  expect_equal(
    reason(transform(base, SS = c(1, 0, 0, 0, 0, 0)), ss), "SS_on_non_dose"
  )
  iv <- "CORE-DOSE-006"
  expect_equal(reason(transform(base, RATE = -3), iv), "invalid_negative_RATE")
  expect_equal(
    reason(transform(base, RATE = AMT, DUR = 4), iv), "AMT_RATE_DUR_mismatch"
  )
  dupe <- "CORE-STRUCT-005"
  expect_equal(reason(rbind(base, base[1, ]), dupe), "exact_duplicate_rows")
  expect_equal(
    reason(rbind(base, transform(base[1, ], DV = 45)), dupe),
    "same_key_different_values"
  )
  f <- pmxdchk::run_nmpk_checks(transform(base, RATE = -3))
  attr(f, "results")[[iv]]$flagged_records$issue <- "private text"
  expect_null(build_ai_evidence(f, iv)$observed_rule_branch)
})

test_that("a run summary keeps skips and failures distinct", {
  f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
  f$status[which(f$status == "pass")[1]] <- "error"
  summary <- ai_review(f, ai_mock(), task = "review_summary")
  expect_equal(summary$counts, c(pass = 11, flag = 18, skip = 8, error = 1))
  expect_setequal(summary$flagged, f$check_id[f$status == "flag"])
  expect_equal(f$severity[match(summary$flagged[1], f$check_id)], "Critical")
  expect_error(ai_review(f[-1, ], ai_mock(), task = "review_summary"), "full")
})

test_that("invalid permissions, tasks and provider requests fail closed", {
  f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
  id <- "CORE-DOSE-001"
  expect_error(build_ai_evidence(f, id, "raw"), "summary")
  expect_error(ai_review(f, ai_mock(), id, scope = "rows"), "summary")
  expect_error(ai_review(f, ai_mock(), id, "review_summary"), "Omit")
  expect_error(ai_review(f, ai_mock(), id, "fix"), "Unknown")
  expect_error(ai_review(f, NULL, id), "offline")
  expect_error(ai_review(f, ai_mock(), "CORE-STUDYTYPE-001"), "flagged")
})

test_that("every registered rule has a specific verification question", {
  catalogue <- pmxdchk::check_catalogue()
  ids <- catalogue$check_id[catalogue$kind == "check"]
  targets <- vapply(ids, query_target, character(1))
  expect_false(query_target("unknown") %in% targets)
  expect_equal(length(unique(targets)), length(ids))
  f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
  for (id in f$check_id[f$status == "flag"]) {
    a <- ai_review(f, ai_mock(), id)
    expect_named(a, c("explanation", "next_step", "draft_query"))
    expect_match(a$draft_query, id, fixed = TRUE)
  }
})
