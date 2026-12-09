flagged_checks <- function(findings) {
  findings$check_id[findings$status %in% c("flag", "error")]
}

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
    expect_setequal(flagged_checks(run_nmpk_checks(case$data)), case$flag)
  }
})

# Whether the package gives the result a case expects: the checks that flag
# it, and the records they flag.
as_expected <- function(case) {
  findings <- run_nmpk_checks(case$data)
  results <- attr(findings, "results")
  setequal(flagged_checks(findings), case$flag) && all(vapply(
    names(case$rows), function(id) {
      setequal(results[[id]]$flagged_records$.rowid, case$rows[[id]])
    }, logical(1)
  ))
}

test_that("each benchmark case is flagged by its checks and by no other", {
  cases <- benchmark_cases()
  ids <- vapply(cases, function(case) case$id, character(1))
  expect_false(anyDuplicated(ids) > 0)
  for (case in cases) {
    # A case with a known gap must still show it: once the package gives the
    # expected result, the gap is closed and its note goes.
    expect_identical(as_expected(case), is.null(case$gap), info = case$id)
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
})
