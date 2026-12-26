test_assistant <- function(mode = "mock", review = function(evidence) {
  list(
    explanation = evidence$check_id, next_step = "Check the source.",
    draft_query = "Please verify the amount."
  )
}) {
  structure(
    list(version = 1L, mode = mode, scope = "summary", review = review),
    class = "pmxdchk_assistant"
  )
}

test_that("ordinary launches do not depend on or show an assistant", {
  app <- run_app(NULL, list(), NULL, "/", "unchanged", setting = "test")
  expect_s3_class(app, "shiny.appobj")
  expect_identical(
    app$appOptions$golem_options, list("unchanged", setting = "test")
  )
  expect_no_match(as.character(mod_findings_ui("test")), "AI Review")
  expect_match(
    as.character(mod_findings_ui("test", test_assistant())), "Offline mock"
  )
  expect_error(run_app(assistant = TRUE), "offline")
  expect_error(run_app(assistant = test_assistant("remote")), "offline")
  bad <- test_assistant()
  bad$scope <- "raw"
  expect_error(run_app(assistant = bad), "summary")
  bad <- test_assistant()
  bad$version <- 2L
  expect_error(run_app(assistant = bad), "offline")
})

test_that("only explicit requests review a flag, without modifying triage", {
  called <- new.env(parent = emptyenv())
  provider <- test_assistant(review = function(evidence) {
    called$payload <- evidence
    test_assistant()$review(evidence)
  })
  f <- run_nmpk_checks(make_duplicate_nmpk(), dataset = "private.csv")
  results <- shiny::reactiveVal(f)
  switch_on <- shiny::reactiveVal(FALSE)
  shiny::testServer(
    mod_findings_server,
    args = list(results_r = results, assistant = provider, enabled = switch_on),
    {
      session$flushReact()
      selected("CORE-STRUCT-005")
      session$setInputs(comment = "Initial note.", state = "reject")
      session$setInputs(`assistant-review` = 1)
      expect_null(called$payload)
      expect_false(output[["assistant-available"]])
      switch_on(TRUE)
      session$flushReact()
      expect_true(output[["assistant-available"]])
      expect_null(called$payload)
      expect_match(output[["assistant-evidence"]]$html, "CORE-STRUCT-008")
      expect_match(output[["assistant-evidence"]]$html, "Subject Records")
      before <- triage()
      session$setInputs(`assistant-review` = 2)
      expect_identical(called$payload, review_evidence(f, selected()))
      expect_true(output[["assistant-open"]])
      expect_match(output[["assistant-draft"]]$html, "Please verify")
      expect_identical(triage(), before)
      session$setInputs(`assistant-dismiss` = 1)
      expect_false(output[["assistant-open"]])
      session$setInputs(`assistant-append` = 1)
      expect_identical(triage(), before)
      session$setInputs(`assistant-review` = 3)
      session$setInputs(`assistant-append` = 2)
      expect_identical(
        comments()[[selected()]],
        "Initial note. [AI mock] Please verify the amount."
      )
      expect_identical(triage()$triage_state, before$triage_state)
      expect_identical(results_r(), f)
      expect_false(output[["assistant-open"]])
      saved <- triage()
      session$setInputs(`assistant-review` = 4)
      session$setInputs(`assistant-append` = 3)
      expect_identical(triage(), saved)
    }
  )
})

test_that("selection, rerun, switch and upload discard unaccepted drafts", {
  f <- run_nmpk_checks(make_duplicate_nmpk())
  results <- shiny::reactiveVal(f)
  switch_on <- shiny::reactiveVal(TRUE)
  shiny::testServer(
    mod_findings_server,
    args = list(
      results_r = results, assistant = test_assistant(), enabled = switch_on
    ),
    {
      session$flushReact()
      selected("CORE-STRUCT-005")
      session$setInputs(`assistant-review` = 1)
      expect_true(output[["assistant-open"]])
      selected("CORE-STRUCT-008")
      session$setInputs(`assistant-append` = 1)
      expect_false(output[["assistant-open"]])
      expect_length(comments(), 0L)
      session$setInputs(`assistant-review` = 2)
      expect_true(output[["assistant-open"]])
      results(run_nmpk_checks(make_duplicate_nmpk()))
      session$flushReact()
      expect_false(output[["assistant-open"]])
      session$setInputs(`assistant-review` = 3)
      switch_on(FALSE)
      session$setInputs(`assistant-append` = 2)
      expect_length(comments(), 0)
      switch_on(TRUE)
      session$flushReact()
      expect_false(output[["assistant-open"]])
      session$setInputs(show = "all")
      selected("CORE-STRUCT-001")
      session$setInputs(`assistant-review` = 4)
      expect_false(output[["assistant-available"]])
      session$setInputs(show = "review")
      session$setInputs(`assistant-review` = 5)
      expect_true(output[["assistant-open"]])
      results(NULL)
      session$flushReact()
      expect_false(output[["assistant-open"]])
      expect_false(output[["assistant-available"]])
    }
  )
})

test_that("a provider failure cannot override rules or inject markup", {
  f <- run_nmpk_checks(make_duplicate_nmpk())
  bad <- test_assistant(review = function(evidence) stop("private error"))
  shiny::testServer(
    mod_findings_server,
    args = list(
      results_r = shiny::reactiveVal(f), assistant = bad,
      enabled = shiny::reactiveVal(TRUE)
    ),
    {
      session$flushReact()
      session$setInputs(`assistant-review` = 1)
      expect_false(output[["assistant-open"]])
      expect_identical(results_r(), f)
      session$setInputs(state = "accept")
      expect_equal(states()[[selected()]], "accept")
    }
  )
  malformed <- test_assistant(review = function(evidence) {
    list(explanation = "Test", next_step = "", draft_query = "Query")
  })
  expect_error(assistant_draft(malformed, list()), "short review text")
  override <- test_assistant(review = function(evidence) list(status = "pass"))
  expect_error(assistant_draft(override, list()), "Unexpected")
  duplicate <- test_assistant(review = function(evidence) {
    list(
      explanation = "One", next_step = "Verify", draft_query = "First",
      draft_query = "Second"
    )
  })
  expect_error(assistant_draft(duplicate, list()), "Unexpected")
  html <- test_assistant(review = function(evidence) {
    list(
      explanation = htmltools::HTML("<script>bad()</script>"),
      next_step = "Test", draft_query = "Query"
    )
  })
  draft <- assistant_draft(html, list())
  expect_match(as.character(shiny::tags$p(draft$explanation)), "&lt;script")
})
