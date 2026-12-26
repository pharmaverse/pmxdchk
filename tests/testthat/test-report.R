report_findings <- function() {
  data <- make_multidose_nmpk()
  data$AMT[data$ID == 1 & data$EVID == 1] <- 0
  data <- data[!(data$ID == 2 & data$EVID == 1), ]
  names(data)[names(data) == "ID"] <- "USUBJIDN"
  run_nmpk_checks(
    data,
    mapping = c(ID = "USUBJIDN"), dataset = "study1.csv"
  )
}

report_html <- function(findings, ..., plots = FALSE) {
  report <- build_check_report(findings, ..., plots = plots)
  as.character(htmltools::renderTags(report)$html)
}

test_that("run_nmpk_checks records how the checks were run", {
  findings <- run_nmpk_checks(
    make_clean_nmpk(), thresholds = list(outlier_nmad = 4)
  )
  expect_equal(attr(findings, "thresholds")$outlier_nmad, 4)
  expect_equal(attr(findings, "dataset")$mapping[["TIME"]], "TIME")
  expect_s3_class(attr(findings, "run_time"), "POSIXct")
})

test_that("the report details the findings to review and lists every check", {
  findings <- report_findings()
  results <- attr(findings, "results")
  html <- report_html(findings)
  expect_match(html, "study1.csv", fixed = TRUE)
  expect_match(html, "threshold: outlier_nmad", fixed = TRUE)
  expect_match(html, "mapping: ID", fixed = TRUE)
  expect_match(html, results[["CORE-DOSE-001"]]$guidance, fixed = TRUE)
  expect_match(html, results[["CORE-DOSE-003"]]$guidance, fixed = TRUE)
  expect_match(html, "1 subject flagged", fixed = TRUE)
  # A check that passed is listed but not described.
  expect_match(html, "CORE-STRUCT-004", fixed = TRUE)
  expect_no_match(html, results[["CORE-STRUCT-004"]]$guidance, fixed = TRUE)

  all <- report_html(findings, detail = "all")
  expect_match(all, results[["CORE-STRUCT-004"]]$guidance, fixed = TRUE)
})

test_that("the report shows review decisions only when they are given", {
  findings <- report_findings()
  expect_no_match(report_html(findings), "Decision", fixed = TRUE)

  triage <- data.frame(
    check_id = c("CORE-DOSE-001", "CORE-DOSE-003"),
    triage_state = c("reject", "accept"),
    triage_comment = c("placebo run-in <script>alert(1)</script>", "")
  )
  html <- report_html(findings, triage = triage)
  expect_match(html, "not an issue", fixed = TRUE)
  expect_match(html, "issue to fix", fixed = TRUE)
  expect_match(html, "placebo run-in &lt;script&gt;", fixed = TRUE)
  expect_no_match(html, "<script>alert", fixed = TRUE)
  expect_match(html, "With a decision", fixed = TRUE)
})

test_that("the report cuts long tables and says so", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1] <- 0 # six flagged dose records
  findings <- run_nmpk_checks(data)
  expect_match(
    report_html(findings, max_rows = 2), "First 2 of 6 rows.", fixed = TRUE
  )
  expect_no_match(report_html(findings), "First [0-9]+ of")
})

test_that("the report of a clean dataset says that nothing was flagged", {
  html <- report_html(run_nmpk_checks(make_clean_nmpk()))
  expect_match(html, "No check flagged this dataset.", fixed = TRUE)
})

test_that("an empty dataset is not reported as a clean result", {
  html <- report_html(run_nmpk_checks(make_clean_nmpk()[0, ]), plots = TRUE)
  expect_match(html, "No checks were completed.", fixed = TRUE)
  expect_match(html, "no data rows", fixed = TRUE)
  expect_no_match(html, "No check flagged this dataset.", fixed = TRUE)
})

test_that("write_check_report writes one self-contained file", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  file <- file.path(dir, "report.html")
  out <- withVisible(write_check_report(report_findings(), file))
  expect_false(out$visible)
  expect_equal(out$value, file)
  expect_equal(list.files(dir, recursive = TRUE), "report.html")
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "<title>Dataset check report</title>", fixed = TRUE)
  expect_match(html, "study1.csv", fixed = TRUE)
  expect_match(html, "threshold: outlier_nmad", fixed = TRUE)
  expect_match(html, "CORE-DOSE-001", fixed = TRUE)
})

test_that("the report module downloads the report with the chosen options", {
  findings <- report_findings()
  triage <- data.frame(
    check_id = "CORE-DOSE-001", triage_state = "accept",
    triage_comment = "ask the programmer"
  )
  shiny::testServer(
    mod_report_server,
    args = list(
      results_r = shiny::reactive(findings),
      triage_r = shiny::reactive(triage)
    ),
    {
      session$setInputs(
        title = "Study 1 QC", detail = "review", max_rows = NA, plots = FALSE
      )
      html <- paste(readLines(output$download, warn = FALSE), collapse = "\n")
      expect_match(html, "<title>Study 1 QC</title>", fixed = TRUE)
      expect_match(html, "ask the programmer", fixed = TRUE)
      expect_no_match(html, "<img", fixed = TRUE)

      session$setInputs(plots = TRUE)
      html <- paste(readLines(output$download, warn = FALSE), collapse = "\n")
      expect_match(html, "data:image/png;base64", fixed = TRUE)
    }
  )
})

test_that("the app hands the review decisions to the report", {
  shiny::testServer(app_server, {
    session$setInputs(`upload-example_issues` = 1)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(run_data = 1)
    triage <- review$triage()
    expect_named(triage, c("check_id", "triage_state", "triage_comment"))
    expect_setequal(triage$check_id, results_rv()$check_id)
  })
})

test_that("the report shows key figures, the outcome bar, and links", {
  html <- report_html(report_findings())
  expect_match(html, "class=\"tile\"", fixed = TRUE)
  expect_match(html, "Subjects", fixed = TRUE)
  expect_match(html, "To review", fixed = TRUE)
  expect_match(html, "class=\"bar\"", fixed = TRUE)
  expect_match(html, "flagged, critical", fixed = TRUE)
  expect_match(html, "href=\"#CORE-DOSE-001\"", fixed = TRUE)
  expect_match(html, "id=\"CORE-DOSE-001\"", fixed = TRUE)
})

test_that("the report draws plots unless they are switched off", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1] <- 0 # six flagged dose records, one per subject
  data$DV[data$ID == 3 & data$EVID == 0][2] <- 5000 # a flagged observation
  findings <- run_nmpk_checks(data)
  n_images <- function(html) lengths(regmatches(html, gregexpr("<img", html)))

  without <- report_html(findings)
  expect_equal(n_images(without), 0)
  expect_no_match(without, "Dataset at a glance", fixed = TRUE)

  with <- report_html(findings, max_subjects = 2, plots = TRUE)
  expect_match(with, "Dataset at a glance", fixed = TRUE)
  expect_match(with, "data:image/png;base64", fixed = TRUE)
  expect_match(
    with, "Profiles of the affected subjects (first 2 of 6)", fixed = TRUE
  )
  expect_gte(n_images(with), 3) # overview, CORE-DOSE-001, CORE-OBS-005
})

test_that("plot_finding_profiles draws one panel per subject", {
  data <- make_multidose_nmpk()
  plot <- plot_finding_profiles(data, c("1", "2"), flagged_rows = c(1L, 3L))
  expect_s3_class(plot, "ggplot")
  expect_equal(nlevels(plot$data$subject), 2)
  # Row 1 is a dose record, row 3 an observation.
  expect_equal(sum(plot$data$flagged), 1)
  expect_null(plot_finding_profiles(data[data$EVID == 1, ], "1"))
})

test_that("write_check_report draws a dataset that needed a mapping", {
  raw <- make_multidose_nmpk()
  names(raw)[names(raw) == "TIME"] <- "AFRLT"
  raw$DV[raw$ID == 3 & raw$EVID == 0][2] <- 5000
  findings <- run_nmpk_checks(raw, mapping = c(TIME = "AFRLT"))
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  write_check_report(findings, file)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "Dataset at a glance", fixed = TRUE)
  expect_match(html, "mapping: TIME", fixed = TRUE)
})

test_that("the report lists the decisions made for single subjects", {
  findings <- report_findings()
  own <- data.frame(
    check_id = "CORE-DOSE-001", ID = "1", triage_state = "reject"
  )
  html <- report_html(findings, subject_triage = own)
  expect_match(html, "Decisions made for single subjects", fixed = TRUE)
  expect_no_match(
    report_html(findings), "Decisions made for single subjects",
    fixed = TRUE
  )
})
test_that("the report counts completed checks separately from skips", {
  f <- run_nmpk_checks(make_clean_nmpk())
  report <- report_html(f)
  completed <- sum(f$kind == "check" & f$status %in% c("pass", "flag"))
  tile <- paste0(
    'tile-value">', completed, "</div>\\s*",
    '<div class="tile-label">Checks run'
  )
  expect_match(report, tile, perl = TRUE)
  expect_match(report, "checks skipped")
})
