test_that("a dataset without MDV is still checked", {
  data <- make_clean_nmpk()
  dataset <- prepare_dataset(data[names(data) != "MDV"])
  expect_equal(dataset$derived, "MDV")
  expect_equal(dataset$data$MDV, data$MDV)
  expect_equal(prepare_dataset(data)$derived, character())

  findings <- run_nmpk_checks(dataset)
  core <- attr(findings, "results")[["CORE-STRUCT-001"]]
  expect_equal(core$status, "flag")
  expect_match(core$message, "MDV was taken from EVID")
  expect_equal(core$summary_table$status, "taken from EVID")
  expect_equal(findings$status[findings$check_id == "CORE-OBS-001"], "pass")
})

test_that("real datasets are flagged only where a reviewer would look", {
  skip_if_not_installed("nlme")
  for (case in benchmark_real_cases()) {
    score <- score_benchmark(case, run_benchmark_case(case))
    expect_true(score$as_expected, info = case$id)
  }
})

test_that("each benchmark case is flagged by its checks and by no other", {
  cases <- benchmark_cases()
  ids <- vapply(cases, function(case) case$id, character(1))
  expect_false(anyDuplicated(ids) > 0)
  for (case in cases) {
    # A case with a known gap must still show it: once the package gives the
    # expected result, the gap is closed and its note goes.
    score <- score_benchmark(case, run_benchmark_case(case))
    problems <- unlist(score$problems)
    detail <- paste(
      c(case$id, paste(names(problems), problems)), collapse = " "
    )
    expect_length(score$problems$errors, 0L)
    expect_identical(score$as_expected, is.null(case$gap), info = detail)
  }
})

test_that("every check of the catalogue has a benchmark case", {
  cases <- benchmark_cases()
  checks <- check_catalogue()
  checks <- checks$check_id[checks$kind == "check"]
  about <- vapply(cases, function(case) case$check, character(1))
  expect_setequal(unique(about), checks)
  flagged <- unlist(lapply(cases, function(case) case$flag))
  expect_setequal(intersect(checks, flagged), checks)
  must_pass <- unlist(lapply(cases, function(case) {
    setdiff(case$watch, c(case$flag, case$skip))
  }))
  expect_setequal(intersect(checks, must_pass), checks)
  expect_true(all(vapply(cases, function(case) {
    case$check %in% case$watch &&
      all(case$skip %in% setdiff(case$watch, case$flag)) &&
      setequal(
        c(names(case$rows), names(case$subjects), names(case$targets)),
        case$flag
      )
  }, logical(1))))
})

test_that("correct rows with a wrong dose reference or severity fail review", {
  case <- Filter(function(x) {
    x$id == "paired-product-outlier"
  }, benchmark_cases())[[1]]
  f <- run_benchmark_case(case)
  expect_true(score_benchmark(case, f)$as_expected)
  attr(f, "results")[[case$check]]$flagged_records$reference_amount <- 1
  attr(f, "results")[[case$check]]$severity <- "Medium"
  score <- score_benchmark(case, f)
  expect_equal(score$problems$wrong_evidence, case$check)
  expect_equal(score$problems$wrong_priority, case$check)
})

test_that("an execution error cannot satisfy a benchmark expectation", {
  case <- benchmark_cases()[[1]]
  findings <- run_nmpk_checks(case$data)
  expect_true(score_benchmark(case, findings)$as_expected)
  findings$status[findings$check_id == case$check] <- "error"
  score <- score_benchmark(case, findings)
  expect_false(score$as_expected)
  expect_equal(score$problems$errors, case$check)
  expect_equal(score$problems$missed, case$check)
})

test_that("a skipped negative control does not count as a pass", {
  case <- Filter(function(x) x$id == "expected-blanks", benchmark_cases())[[1]]
  findings <- run_nmpk_checks(case$data)
  expect_true(score_benchmark(case, findings)$as_expected)
  findings$status[findings$check_id == case$check] <- "skip"
  score <- score_benchmark(case, findings)
  expect_false(score$as_expected)
  expect_equal(score$problems$wrong_status, case$check)
  case$skip <- case$check
  expect_true(score_benchmark(case, findings)$as_expected)
})

test_that("the benchmark identifies extra flags and incorrect rows", {
  case <- Filter(function(x) x$id == "zero-dose", benchmark_cases())[[1]]
  findings <- run_nmpk_checks(case$data)
  case$rows[[case$check]] <- case$rows[[case$check]] + 1L
  findings$status[findings$check_id == "CORE-OBS-001"] <- "flag"
  score <- score_benchmark(case, findings)
  expect_false(score$as_expected)
  expect_equal(score$problems$wrong_rows, case$check)
  expect_equal(score$problems$extra, "CORE-OBS-001")
})

test_that("a flag on the wrong subject does not satisfy the benchmark", {
  case <- Filter(function(x) x$id == "no-dose-record", benchmark_cases())[[1]]
  findings <- run_nmpk_checks(case$data)
  expect_true(score_benchmark(case, findings)$as_expected)
  attr(findings, "results")[[case$check]]$subjects <- "15"
  score <- score_benchmark(case, findings)
  expect_false(score$as_expected)
  expect_equal(score$problems$wrong_subjects, case$check)
})

test_that("the right ID in the wrong period cannot satisfy a sparse case", {
  data <- bench_crossover(4)
  data <- data[!(data$ID == 5 & data$OCC == 2 & data$TIME > 0.5), ]
  id <- "CORE-OBS-006"
  case <- bench_case(
    "test", id, "Test", "Test", data, flag = id,
    targets = list("CORE-OBS-006" = "ID=5, OCC=2, n_quantifiable=1")
  )
  findings <- run_nmpk_checks(data)
  expect_true(score_benchmark(case, findings)$as_expected)
  attr(findings, "results")[[id]]$subject_list$OCC <- 1
  expect_equal(score_benchmark(case, findings)$problems$wrong_targets, id)
})

test_that("pooled cases verify all affected subjects and both study blocks", {
  case <- Filter(function(x) x$id == "ids-reused", benchmark_cases())[[1]]
  findings <- run_nmpk_checks(case$data)
  results <- attr(findings, "results")
  results[[case$check]]$subjects <- as.character(15:1)
  attr(findings, "results") <- results
  expect_true(score_benchmark(case, findings)$as_expected)
  results[[case$check]]$subjects <- "1"
  results[["CORE-STRUCT-005"]]$flagged_records <-
    results[["CORE-STRUCT-005"]]$flagged_records[1:165, ]
  attr(findings, "results") <- results
  score <- score_benchmark(case, findings)
  expect_false(score$as_expected)
  expect_equal(score$problems$wrong_subjects, case$check)
  expect_equal(score$problems$wrong_rows, "CORE-STRUCT-005")
})

test_that("a study flag must identify the right variable in the summary", {
  case <- Filter(function(x) {
    x$id == "concentration-units-by-study"
  }, benchmark_cases())[[1]]
  findings <- run_nmpk_checks(case$data)
  expect_true(score_benchmark(case, findings)$as_expected)
  tab <- attr(findings, "results")[[case$check]]$summary_table
  tab$flagged <- tab$variable == "WT"
  attr(findings, "results")[[case$check]]$summary_table <- tab
  score <- score_benchmark(case, findings)
  expect_false(score$as_expected)
  expect_equal(score$problems$wrong_targets, case$check)
})

test_that("the pooled comparison counts subjects separately at each time", {
  cases <- cases_pooled_boundaries()
  for (id in c("one-matched-time", "five-per-study")) {
    case <- Filter(function(x) x$id == id, cases)[[1]]
    findings <- run_nmpk_checks(case$data)
    tab <- attr(findings, "results")[[case$check]]$summary_table
    dv <- tab[tab$variable == "DV/AMT", ]
    times <- if (id == "one-matched-time") 1 else 1:2
    expect_equal(sort(dv$time), rep(times, each = 2))
    expect_true(all(dv$n_subjects == 5))
    expect_true(all(dv$flagged == (id == "five-per-study")))
  }
})

test_that("explicit and scheduled doses agree until a reset", {
  intervals <- lapply(cases_blq_intervals(), function(case) {
    since <- since_dose(case$data)
    obs <- case$data$EVID == 0
    list(
      time = since$time[obs], amount = since$amount[obs],
      changed = diff(since$interval[obs]) != 0
    )
  })
  expect_equal(intervals[[1]], intervals[[2]])
  expect_equal(intervals[[2]]$time, c(1, 11.9, 1))
  expect_equal(intervals[[2]]$amount, c(50, 50, 100))
  expect_equal(intervals[[2]]$changed, c(FALSE, TRUE))
  expect_equal(intervals[[3]]$time, c(1, 11.9, 13))
  expect_equal(intervals[[3]]$amount, rep(50, 3))
  expect_false(any(intervals[[3]]$changed))
})
