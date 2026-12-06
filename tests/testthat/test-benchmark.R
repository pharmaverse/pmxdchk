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
  # Quinidine: one concentration a fifth of the others at that time after
  # dose, and the age of 7 subjects, who grew a year older in follow-up.
  expect_setequal(
    flagged_checks(run_nmpk_checks(bench_quinidine())),
    c("CORE-OBS-005", "CORE-COV-001")
  )
  # Phenobarbital: 5 later doses the size of a loading dose, and the weight of
  # the 2 heaviest neonates.
  expect_setequal(
    flagged_checks(run_nmpk_checks(bench_phenobarbital())),
    c("CORE-DOSE-002", "CORE-COV-004")
  )
})

test_that("each benchmark case is flagged by its checks and by no other", {
  for (case in benchmark_cases()) {
    findings <- run_nmpk_checks(case$data)
    expect_setequal(flagged_checks(findings), case$flag)
    for (id in names(case$rows)) {
      records <- attr(findings, "results")[[id]]$flagged_records
      expect_setequal(records$.rowid, case$rows[[id]])
    }
  }
})
