study_args <- function(provider) {
  findings <- pmxdchk::run_nmpk_checks(study_data())
  list(
    provider = provider, results_r = function() findings,
    enabled = function() TRUE
  )
}

test_that("local search and reviewer scope are outside the provider request", {
  p <- ai_ollama("demo", documents = TRUE)
  shiny::testServer(mod_study_server, args = study_args(p), {
    session$setInputs(input_type = "paste", text = paste(
      c(rep("other", 38), "PK draw 1 h +/- 0.2 h", "private clause"),
      collapse = "\n"
    ), load = 1)
    session$setInputs(search = "pk DRAW")
    expect_match(output$matches$html, "39")
    session$setInputs(first = 39, last = 39, local_extract = 1)
    expect_equal(nrow(drafts()), 1)
    initial <- choices()
    token <- fingerprint(request())
    session$setInputs(timing_filter = "PERIOD=2", timing_group = "OCC")
    expect_equal(drafts()$group, "ID;OCC")
    expect_equal(drafts()$where, "PERIOD=2")
    expect_false(initial %in% choices())
    expect_identical(fingerprint(request()), token)
    expect_no_match(json_text(request()), "private clause|PERIOD=2|OCC")
    session$setInputs(selected = choices(), reviewer = "QA", units = "TIME=h")
    session$setInputs(scope_ok = TRUE, approve = 1)
    expect_equal(report()$status, "review")
    expect_equal(report()$where, "PERIOD=2")
    expect_match(report()$origin, "reviewer scope")
    session$setInputs(timing_filter = "PERIOD>1")
    expect_null(report())
    expect_null(drafts())
    expect_match(output$proposals$html, "filter")
    session$setInputs(timing_filter = "", timing_group = "")
    expect_equal(drafts()$where, "")
  })
})

test_that("PK preview and local scope confirmation are independent", {
  provider <- ai_ollama("demo", documents = TRUE)
  calls <- new.env()
  calls$n <- 0
  testthat::local_mocked_bindings(
    send_chat = function(provider, body, validate, async) {
      calls$n <- calls$n + 1
      expect_true(async)
      expect_match(body$messages[[1]]$content, "pk_draw")
      validate(list(facts = list(list(
        event = "pk_draw", line = 2, time = 1, unit = "hr", plus_minus = 0.1
      )), unresolved = list()))
    }
  )
  shiny::testServer(mod_study_server, args = study_args(provider), {
    session$setInputs(
      input_type = "paste", text = "Other\nPK draw at 1 h +/- 0.1 h", load = 1
    )
    session$setInputs(first = 1, last = 2)
    expect_equal(route(), "facts")
    expect_false(can_approve())
    old <- fingerprint(fact_request(provider, selected()))
    session$setInputs(first = 2, extract = old)
    expect_equal(calls$n, 0)
    session$setInputs(local_extract = 1)
    expect_equal(drafts()$origin, "Local PK")
    expect_equal(calls$n, 0)
    token <- fingerprint(fact_request(provider, selected()))
    expect_match(output$excerpt$html, token)
    session$setInputs(extract = token)
    expect_equal(calls$n, 1)
    expect_match(drafts()$origin, "ollama:demo")
    expect_match(output$proposals$html, "1 h")
    session$setInputs(
      selected = choices(), reviewer = "QA", units = "TIME=h", approve = 1
    )
    expect_null(report())
    expect_match(problem(), "scope")
    expect_false(can_approve())
    expect_match(output$unit_hint, "TIME=h")
    session$setInputs(scope_ok = TRUE, approve = 2)
    expect_true(can_approve())
    expect_equal(report()$status, "pass")
    session$setInputs(selected = character())
    session$setInputs(selected = choices(), approve = 3)
    expect_null(report())
    expect_match(problem(), "scope")
    session$setInputs(scope_ok = FALSE)
    expect_null(report())
    session$setInputs(task = "general", extract = token)
    expect_null(document())
    expect_null(drafts())
    expect_equal(calls$n, 1)
  })
})

test_that("structured uploads stay local and clear old approvals", {
  path <- tempfile(fileext = ".csv")
  readr::write_csv(data.frame(
    Dataset = c("ADPPK", "ADPPK", "ADSL"), Variable = c("ROW", "ARM", "ARM"),
    Type = c("num", "text", "text"), Length = c(8, 1, 8)
  ), path)
  file <- data.frame(datapath = path, name = "spec.csv", size = file.size(path))
  provider <- ai_ollama("demo", documents = TRUE)
  calls <- new.env()
  calls$n <- 0
  testthat::local_mocked_bindings(
    send_chat = function(...) calls$n <- calls$n + 1
  )
  shiny::testServer(mod_study_server, args = study_args(provider), {
    session$setInputs(input_type = "file", file = file, task = "auto", load = 1)
    expect_equal(route(), "spec")
    expect_false(output$is_workbook)
    expect_match(output$bounds$html, "ADPPK")
    expect_null(selected())
    session$setInputs(dataset = "ADPPK")
    expect_equal(nrow(drafts()), 3)
    expect_true(all(drafts()$origin == "Local spec"))
    expect_no_match(output$excerpt$html, "send|http")
    session$setInputs(
      extract = fingerprint(extraction_request(provider, selected()))
    )
    expect_equal(calls$n, 0)
    old <- choices()
    session$setInputs(
      selected = old, units = "", reviewer = "QA", scope_ok = TRUE, approve = 1
    )
    expect_true(can_approve())
    expect_true(all(report()$status == "pass"))
    expect_match(output$report$html, "ARM")
    session$setInputs(dataset = "ADSL")
    expect_null(report())
    expect_false(can_approve())
    expect_equal(nrow(drafts()), 2)
    session$setInputs(selected = old, approve = 2)
    expect_null(report())
    session$setInputs(dataset = "")
    expect_null(selected())
    session$setInputs(task = "general", load = 2)
    expect_equal(route(), "spec")
    expect_equal(calls$n, 0)
  })
})

test_that("disabled document requests still permit private R-only checks", {
  provider <- ai_ollama("demo")
  shiny::testServer(mod_study_server, args = study_args(provider), {
    session$setInputs(
      input_type = "paste", text = "Variable,Type,Length\nARM,text,20", load = 1
    )
    expect_equal(route(), "spec")
    expect_equal(nrow(drafts()), 2)
    session$setInputs(text = "PK draw 4 h +/-60 minutes", load = 2)
    session$setInputs(first = 1, last = 1, local_extract = 1)
    expect_null(drafts())
    expect_match(output$proposals$html, "mixed time units")
    expect_no_match(output$excerpt$html, "send|http")
    session$setInputs(task = "spec", text = "No suitable columns.", load = 3)
    expect_null(document())
    expect_null(drafts())
    expect_match(problem(), "specification")
    expect_null(output$excerpt)
  })
})
