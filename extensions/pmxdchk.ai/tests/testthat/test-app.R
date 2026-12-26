test_that("only an explicitly appended query reaches the report and CSV", {
  app <- pmxdchk::run_app(assistant = ai_mock())
  shiny::testServer(app, {
    session$setInputs(`upload-example_issues` = 1)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(run_data = 1, assistant_enabled = TRUE)
    session$setInputs(
      `report-title` = "Offline review", `report-detail` = "review",
      `report-plots` = FALSE, `report-max_rows` = 2,
      `findings-comment` = "Original note."
    )
    report <- function() {
      paste(readLines(output[["report-download"]], warn = FALSE), collapse = "")
    }
    csv <- function() {
      utils::read.csv(output[["findings-dl_findings"]], check.names = FALSE)
    }
    original <- csv()
    initial <- report()
    expect_true(grepl("Original note.", initial, fixed = TRUE))
    session$setInputs(`findings-assistant-review` = 1)
    expect_match(output[["findings-assistant-draft"]]$html, "CORE-DOSE-007")
    expect_identical(csv(), original)
    expect_false(grepl("Could you verify", report(), fixed = TRUE))
    session$setInputs(`findings-assistant-append` = 1)
    after <- csv()
    label <- "Original note. [AI mock] CORE-DOSE-001:"
    expect_true(grepl(label, report(), fixed = TRUE))
    expect_equal(sum(startsWith(after$triage_comment, label)), 1L)
    after$triage_comment <- original$triage_comment
    expect_identical(after, original)
  })
})
