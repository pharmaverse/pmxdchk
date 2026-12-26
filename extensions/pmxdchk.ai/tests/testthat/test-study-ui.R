test_that("a source upload cannot be reused across runs by accident", {
  f <- shiny::reactiveVal(pmxdchk::run_nmpk_checks(study_data()))
  path <- tempfile(fileext = ".csv")
  tab <- data.frame(SEQ = 1:6, GRP = "A")
  readr::write_csv(tab, path)
  file <- data.frame(datapath = path, name = "src.csv", size = file.size(path))
  shiny::testServer(mod_study_server, args = list(
    provider = ai_mock(), enabled = function() TRUE, results_r = f
  ), {
    doc <- "QC | source_match | ARM | GRP | | | ROW=SEQ | 0"
    session$setInputs(input_type = "paste", text = doc)
    load_source <- function(i) {
      session$setInputs(load = i)
      session$setInputs(first = 1, last = 1)
      session$setInputs(extract = i)
      session$setInputs(selected = choices(), units = "", reviewer = "QA")
    }
    load_source(1)
    old_source <- source_id()
    do.call(session$setInputs, stats::setNames(list(file), old_source))
    session$setInputs(approve = 1)
    expect_equal(report()$status, "pass")
    f(pmxdchk::run_nmpk_checks(transform(study_data(), WT = 72)))
    session$flushReact()
    load_source(2)
    expect_false(identical(source_id(), old_source))
    do.call(session$setInputs, stats::setNames(list(file), old_source))
    session$setInputs(approve = 2)
    expect_equal(report()$status, "skip")
  })
})

test_that("local source readers preserve XPT keys and reject other formats", {
  skip_if_not_installed("haven")
  file <- tempfile(fileext = ".xpt")
  haven::write_xpt(data.frame(SEQ = 1:6, USUBJID = "0001"), file)
  upload <- data.frame(
    name = "ex.xpt", datapath = file, size = file.size(file)
  )
  x <- local_source(upload)
  expect_equal(as.character(x$USUBJID), rep("0001", 6))
  expect_equal(as.numeric(x$SEQ), 1:6)
  match <- test_rule(
    "source_match", "USUBJID", "ARM", group = "ROW=SEQ",
    source = x, data = transform(study_data(), ARM = "0001")
  )
  expect_equal(match$status, "pass")
  upload$name <- "input.docx"
  expect_error(local_source(upload), "CSV")
})

test_that("the complete app keeps the excerpt while inputs are registered", {
  shiny::testServer(pmxdchk::run_app(assistant = ai_mock()), {
    session$setInputs(`upload-example_issues` = 1, assistant_enabled = TRUE)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(run_data = 1)
    session$setInputs(`enhanced-rules-input_type` = "example")
    session$setInputs(`enhanced-rules-load` = 1)
    session$setInputs(
      `enhanced-rules-first` = 1, `enhanced-rules-last` = 9
    )
    expect_true(output[["enhanced-rules-ready"]])
    session$setInputs(`enhanced-rules-extract` = 1)
    expect_true(output[["enhanced-rules-has_rules"]])
    session$setInputs(`settings-outlier_nmad` = 4)
    expect_false(output[["enhanced-rules-ready"]])
    expect_false(output[["enhanced-rules-has_rules"]])
  })
})

test_that("study review requires local consent, selection and a current run", {
  f <- shiny::reactiveVal(pmxdchk::run_nmpk_checks(study_data()))
  on <- shiny::reactiveVal(FALSE)
  shiny::testServer(mod_study_server, args = list(
    provider = ai_mock(), enabled = on, results_r = f
  ), {
    session$setInputs(
      input_type = "example", load = 1, units = "", reviewer = ""
    )
    expect_null(document())
    on(TRUE)
    session$setInputs(load = 2)
    expect_equal(nrow(document()), 9)
    session$setInputs(first = 1, last = 9, kind = "dose")
    expect_equal(nrow(selected()), 9)
    expect_null(drafts())
    session$setInputs(extract = 1)
    expect_equal(nrow(drafts()), 8)
    expect_match(as.character(output$proposals$html), "ENH-PROT-001")
    session$setInputs(approve = 1)
    expect_match(problem(), "Select")
    expect_null(report())
    old <- choices()[1]
    session$setInputs(selected = old, reviewer = "QA", units = "AMT=mg")
    session$setInputs(approve = 2)
    expect_equal(report()$status, "flag")
    expect_match(as.character(output$report$html), "R001")
    session$setInputs(last = 2)
    expect_null(report())
    expect_null(drafts())
    session$setInputs(extract = 2)
    expect_false(old %in% choices())
    session$setInputs(selected = old, approve = 3)
    expect_null(report())
    session$setInputs(selected = choices()[1], approve = 4)
    expect_equal(report()$reviewer, "QA")
    f(pmxdchk::run_nmpk_checks(study_data()[1:4, ]))
    session$flushReact()
    expect_null(document())
    expect_null(report())
    session$setInputs(load = 3)
    session$setInputs(first = 1, last = 1)
    session$setInputs(
      line = 1, kind = "dose", field = "", values = "54", unit = "mg",
      where = "", group = "", tolerance = 0, quote = "", add = 1
    )
    expect_equal(drafts()$origin, "Manual")
    on(FALSE)
    session$flushReact()
    expect_null(document())
    expect_null(drafts())
    session$setInputs(approve = 5)
    expect_null(report())
  })
})

test_that("plain pasted text can be adjudicated without calling a model", {
  on <- function() TRUE
  f <- function() pmxdchk::run_nmpk_checks(study_data())
  shiny::testServer(mod_study_server, args = list(
    provider = ai_mock(), enabled = on, results_r = f
  ), {
    session$setInputs(input_type = "paste", text = "Dose 100 mg", load = 1)
    session$setInputs(first = 1, last = 1, extract = 1)
    expect_null(drafts())
    session$setInputs(
      line = 1, kind = "dose", field = "", values = "100", unit = "mg",
      where = "", group = "", tolerance = 0, quote = "", add = 1
    )
    expect_equal(drafts()$quote, "Dose 100 mg")
    session$setInputs(units = "AMT=mg", reviewer = "QA", selected = choices())
    session$setInputs(approve = 1)
    expect_equal(report()$status, "pass")
    session$setInputs(text = "Dose 50 mg")
    expect_null(report())
    expect_null(drafts())
  })
})

test_that("exports preserve numbers and neutralize formula starters", {
  path <- tempfile(fileext = ".csv")
  table <- data.frame(
    note = c("=1+2", " @user", "-1+1", "+1", "Arm A"), number = -1:3
  )
  write_study_csv(table, path)
  actual <- utils::read.csv(path, stringsAsFactors = FALSE)
  expect_true(all(startsWith(actual$note[1:4], "'")))
  expect_equal(actual$note[5], "Arm A")
  expect_equal(actual$number, table$number)
  source <- local_source(data.frame(
    name = "example.csv", size = file.size(path), datapath = path
  ))
  expect_equal(source$number, as.character(table$number))
})
