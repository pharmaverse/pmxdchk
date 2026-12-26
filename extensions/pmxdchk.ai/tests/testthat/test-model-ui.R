test_that("model mode preserves decisions in a full Shiny session", {
  p <- ai_ollama("local-test", max_scope = "subject")
  id <- "CORE-DOSE-001"
  findings <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
  history <- new.env()
  history$sent <- list()
  testthat::local_mocked_bindings(
    send_chat = function(provider, body, validate, async) {
      history$sent <- c(history$sent, list(body))
      validate(model_answer())
    }
  )
  ui <- as.character(mod_model_ui("review", p))
  expect_match(ui, "L3: One ID window", fixed = TRUE)
  expect_match(as.character(mod_workspace_ui("workspace")), "notice")
  expect_match(as.character(job_message("pending")), "Waiting")
  expect_match(as.character(job_message("error")), "unchanged")
  shiny::testServer(pmxdchk::run_app(assistant = p), {
    session$setInputs(`upload-example_issues` = 1)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(run_data = 1)
    expect_false(output[["findings-assistant-available"]])
    session$setInputs(assistant_enabled = TRUE)
    expect_true(output[["findings-assistant-available"]])
    expect_match(output[["enhanced-study"]]$html, "disabled")
    expect_length(history$sent, 0)
    download <- function() {
      utils::read.csv(output[["findings-dl_findings"]], check.names = FALSE)
    }
    original <- download()
    session$setInputs(`findings-assistant-scope` = "flagged")
    expected <- review_request(
      p, build_ai_evidence(findings, id, "flagged"), FALSE
    )$body
    token <- fingerprint(expected)
    expect_match(output[["findings-assistant-evidence"]]$html, token)
    session$setInputs(`findings-assistant-send` = token)
    expect_identical(history$sent, list(expected))
    expect_match(output[["findings-assistant-draft"]]$html, "Possible cause")
    expect_identical(download(), original)
    session$setInputs(`findings-assistant-append` = 1)
    updated <- download()
    expect_equal(sum(grepl("AI draft", updated$triage_comment)), 1)
    updated$triage_comment <- original$triage_comment
    expect_identical(updated, original)
    session$setInputs(assistant_enabled = FALSE)
    expect_false(output[["findings-assistant-available"]])
    expect_length(history$sent, 1L)
  })
})

test_that("only a human verification request can become a comment", {
  for (query in c(
    "SELECT * FROM pk WHERE AMT IS NULL;",
    "Could you please SELECT AMT FROM PK?",
    "Please verify [subject ID] against the source.",
    "Please review subject 594 in row 14.",
    "Could you check CORE-DOSE-001?",
    "Could you verify patient XXX?",
    "Dose data confirmed."
  )) {
    draft <- model_answer()
    draft$draft_query <- query
    expect_error(validate_review(draft, "CORE-DOSE-001", FALSE), "human")
  }
  draft <- model_answer()
  draft$draft_query <- "Could you please verify the dose against the source?"
  expect_identical(
    validate_review(draft, "CORE-DOSE-001", FALSE)$draft_query,
    draft$draft_query
  )
})

test_that("the main citation must be first, and prose cannot invent IDs", {
  ids <- c("CORE-DOSE-001", "CORE-OBS-001")
  answer <- model_answer()
  answer$evidence_ids <- as.list(rev(ids))
  expect_error(validate_review(answer, ids, FALSE), "citation")
  answer <- model_answer()
  answer$explanation <- "Check core-dose-999 as well."
  expect_error(validate_review(answer, ids, FALSE), "citation")
})

test_that("review jobs ignore repeated sends and late completions", {
  shiny::testServer(function(input, output, session) {
    job <- review_job(session)
    wait <- new.env()
    request <- function() {
      promises::promise(function(resolve, reject) wait$finish <- resolve)
    }
  }, {
    job$run(request)
    job$run(function() stop("Do not run twice"))
    expect_equal(job$state()$stage, "pending")
    job$clear()
    wait$finish("Late response")
    later::run_now(0.1)
    expect_equal(job$state()$stage, "idle")
    job$run(function() stop("sensitive error"))
    expect_equal(job$state()$stage, "error")
    expect_null(job$state()$value)
  })
})

test_that("a rejected model answer offers a separate local template only", {
  provider <- ai_ollama("test")
  f <- synthetic_findings()
  calls <- new.env()
  calls$appended <- NULL
  testthat::local_mocked_bindings(
    send_chat = function(...) stop("private model error")
  )
  shiny::testServer(mod_model_server, args = list(
    provider = provider, enabled = function() TRUE,
    selected = function() "CORE-DOSE-001", results_r = function() f,
    append_query = function(id, query) calls$appended <- query
  ), {
    session$flushReact()
    session$setInputs(local_query = "stale")
    expect_null(calls$appended)
    session$setInputs(
      send = fingerprint(review_request(provider, evidence(), FALSE)$body)
    )
    expect_match(output$draft$html, "Local template")
    expect_no_match(output$draft$html, "private model error")
    session$setInputs(append = 1, local_query = "stale")
    expect_null(calls$appended)
    session$setInputs(local_query = fingerprint(evidence()))
    expect_match(calls$appended, "Local template")
    expect_match(calls$appended, "administered amount")
    expect_equal(job$state()$stage, "idle")
  })
})

test_that("only the current preview can be sent and changes restore L1", {
  f <- synthetic_findings()
  provider <- ai_custom("demo", "http://127.0.0.1:1234/chat",
    max_scope = "subject"
  )
  on <- shiny::reactiveVal(FALSE)
  id <- shiny::reactiveVal("CORE-DOSE-001")
  calls <- new.env()
  calls$n <- 0
  calls$query <- NULL
  testthat::local_mocked_bindings(
    send_chat = function(provider, body, validate, async) {
      calls$n <- calls$n + 1
      validate(model_answer())
    }
  )
  shiny::testServer(mod_model_server, args = list(
    provider = provider, enabled = on, selected = id, results_r = function() f,
    append_query = function(id, query) calls$query <- query
  ), {
    session$setInputs(scope = "summary", send = "not previewed")
    expect_null(evidence())
    on(TRUE)
    session$flushReact()
    token <- function() {
      fingerprint(review_request(provider, evidence(), FALSE)$body)
    }
    old <- token()
    session$setInputs(scope = "flagged", send = old)
    expect_equal(scope(), "flagged")
    expect_equal(calls$n, 0)
    expect_match(as.character(output$evidence$html), token())
    session$setInputs(send = token())
    expect_equal(calls$n, 1)
    expect_null(calls$query)
    session$setInputs(append = 1)
    expect_match(calls$query, "Please confirm")
    session$setInputs(scope = "subject", subject = "unshared-PK01")
    expect_equal(evidence()$scope, "subject")
    id("CORE-DOSE-007")
    session$flushReact()
    expect_equal(scope(), "summary")
    session$setInputs(scope = "flagged")
    on(FALSE)
    session$flushReact()
    expect_equal(scope(), "summary")
    expect_equal(job$state()$stage, "idle")
    expect_equal(calls$n, 1)
  })
})
