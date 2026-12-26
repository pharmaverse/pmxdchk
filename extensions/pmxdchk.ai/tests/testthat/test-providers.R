test_that("run requests use trusted metadata without dataset attributes", {
  f <- synthetic_findings()
  f$message <- f$title <- f$unit <- f$severity <- "unshared-content"
  s <- review_summary(f)
  expect_identical(s$context$check_id, s$flagged)
  expect_true(all(s$context$n_flagged > 0))
  expect_true("Dose AMT Validity" %in% s$context$title)
  payload <- review_request(ai_ollama("test"), s, TRUE)$body
  expect_match(json_text(payload), "Dose AMT Validity")
  expect_no_match(json_text(payload), "unshared|1580000|rowid|USUBJID")
})

test_that("providers validate destinations and never display credentials", {
  expect_error(ai_custom("m", "http://intranet/v1"), "HTTPS")
  expect_error(ai_custom("m", "http://localhost.evil.test/a"), "HTTPS")
  expect_error(ai_custom("m", "https://someone:pw@example.org/a"))
  expect_error(ai_custom("m", "https://example.org/a?token=test"))
  expect_error(ai_ollama("m", "https://example.org"), "loopback")
  expect_error(ai_ollama("m:cloud"), "local Ollama")
  expect_error(ai_openai("m", api_key = ""), "key")
  expect_error(ai_azure("m", "https://test.other", "abc"), "Azure")
  expect_error(ai_ollama("m", timeout = Inf), "timeout")
  expect_error(ai_ollama("m", max_scope = "raw"), "scope")
  expect_error(ai_ollama("m", documents = 1L), "documents")
  expect_error(ai_custom("", "https://example.org/"), "model")
  provider <- ai_openai("test", "secret-placeholder")
  expect_no_match(
    paste(capture.output(print(provider)), collapse = ""), "secret"
  )
  provider$url <- "https://other.example.org"
  expect_error(chat_request(provider, list()), "destination changed")
})

test_that("L2 and L3 are bounded and do not include source identifiers", {
  f <- synthetic_findings()
  id <- "CORE-DOSE-001"
  rows <- build_ai_evidence(f, id, "flagged")
  expect_false(any(c("TIME", "ID", "NTIME") %in% names(rows$records)))
  subject <- build_ai_evidence(f, id, "subject", "unshared-PK01")
  expect_equal(nrow(subject$records), 15L)
  expect_true(subject$truncated)
  expect_equal(subject$records$TIME[1], 0)
  expect_true(any(subject$records$flagged_row))
  for (e in list(rows, subject, build_ai_evidence(f, id))) {
    expect_no_match(json_text(e), "unshared|1580000|rowid|USUBJID")
  }
  ss <- build_ai_evidence(f, "CORE-DOSE-007", "flagged")
  expect_true(ss$truncated)
  expect_equal(nrow(ss$records), 10L)
  expect_error(build_ai_evidence(f, id, "subject", "wrong"), "unambiguous")
  expect_error(build_ai_evidence(f, id, "summary", "A"), "subject")
  attr(f, "results")[["CORE-INT-001"]]$subjects <- "unshared-PK01"
  expect_error(build_ai_evidence(f, id, "subject", "unshared-PK01"))
  expect_error(build_ai_evidence(f, "CORE-INT-001", "flagged"))
})

test_that("model consent and scope are enforced before any request", {
  f <- synthetic_findings()
  p <- ai_ollama("test")
  id <- "CORE-DOSE-001"
  expect_s3_class(pmxdchk::run_app(assistant = p), "shiny.appobj")
  expect_error(ai_review(f, p, id), "confirm")
  expect_error(ai_review(f, p, id, scope = "subject", confirm = TRUE), "scope")
  expect_error(ai_review(f, p, task = "review_summary"), "confirm")
  expect_equal(ai_review(f, p, id, "related"), build_ai_evidence(f, id)$related)
  expect_error(ai_review(f, ai_mock(), id, "hypothesis"), "model")
})

test_that("all four providers send structured requests and decode replies", {
  f <- synthetic_findings()
  id <- "CORE-DOSE-001"
  providers <- list(
    ai_openai("m", "placeholder-key"),
    ai_azure("m", "https://unit.openai.azure.com", "placeholder-key"),
    ai_custom("m", "https://internal.example.org/v1/chat/completions"),
    ai_ollama("m")
  )
  for (p in providers) {
    req <- review_request(p, build_ai_evidence(f, id), FALSE)
    expect_identical(req$body$stream, FALSE)
    expect_no_match(json_text(req$body), "placeholder-key|unshared")
    http <- chat_request(p, req$body)
    expect_false(http$options$followlocation)
    expect_no_match(
      paste(capture.output(print(http)), collapse = ""), "placeholder"
    )
    if (p$kind == "ollama") expect_equal(req$body$format$type, "object")
    if (p$kind == "openai") expect_false(req$body$store)
    if (p$kind == "azure") expect_match(p$url, "/openai/v1/chat/completions")
    reply <- mock_http(chat_fixture(kind = p$kind))
    result <- httr2::with_mocked_responses(
      function(req) reply, ai_review(f, p, id, confirm = TRUE)
    )
    expect_identical(result$evidence_ids, id)
    expect_match(result$modeling_impact, "predictions")
  }
})

test_that("invalid citations, refusal, interruption and errors fail closed", {
  p <- ai_openai("m", "placeholder")
  validate <- function(x) validate_review(x, "CORE-DOSE-001", FALSE)
  bad <- model_answer()
  bad$explanation <- "Invented CORE-OBS-999"
  expect_error(validate(bad), "citation")
  bad$explanation <- "<script>alert()</script>"
  expect_error(validate(bad), "plain text")
  bad$explanation <- NA_character_
  expect_error(validate(bad), "fields")
  expect_error(validate(model_answer("CORE-OBS-003")), "citation")
  resp <- chat_fixture()
  resp$choices[[1]]$finish_reason <- "length"
  expect_error(chat_response(mock_http(resp), p, validate), "incomplete")
  resp <- chat_fixture()
  resp$choices[[1]]$message$refusal <- "private content"
  expect_error(chat_response(mock_http(resp), p, validate), "incomplete")
  expect_error(chat_response(mock_http(resp, 401), p, validate), "HTTP 401")
  expect_error(chat_response(mock_http(resp, 302), p, validate), "HTTP 302")
  expect_error(httr2::with_mocked_responses(
    function(req) stop("private content"),
    send_chat(p, list(), validate)
  ), "connection failed")
})

test_that("the compatible provider works over loopback HTTP", {
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  # The server's locals otherwise inherit the entire test environment.
  app$locals <- new.env(parent = baseenv())
  app$use(webfakes::mw_json())
  handler <- function(req, res) {
    stopifnot(
      !"pmxdchk.ai" %in% loadedNamespaces(),
      identical(req$json$model, "loopback-test"),
      identical(req$get_header("Authorization"), "Bearer dummy"),
      !grepl("unshared", req$json$messages[[2]]$content)
    )
    answer <- list(
      explanation = "Review dosing.", hypothesis = "Possible data issue.",
      modeling_impact = "Potential bias.", next_step = "Check source.",
      draft_query = "Confirm AMT?", evidence_ids = list("CORE-DOSE-001")
    )
    message <- list(content = as.character(jsonlite::toJSON(
      answer,
      auto_unbox = TRUE
    )))
    res$send_json(list(choices = list(list(
      finish_reason = "stop", message = message
    ))), auto_unbox = TRUE)
  }
  environment(handler) <- baseenv()
  app$post("/chat", handler)
  service <- webfakes::local_app_process(app)
  p <- ai_custom("loopback-test", service$url("/chat"), "dummy")
  answer <- ai_review(synthetic_findings(), p, "CORE-DOSE-001", confirm = TRUE)
  expect_identical(answer$draft_query, "Confirm AMT?")
  evidence <- build_ai_evidence(synthetic_findings(), "CORE-DOSE-001")
  state <- new.env()
  promises::then(
    model_review(p, evidence, async = TRUE),
    function(x) state$reply <- x,
    function(e) state$error <- conditionMessage(e)
  )
  until <- Sys.time() + 10
  while (is.null(state$reply) && is.null(state$error) && Sys.time() < until) {
    later::run_now(0.05)
  }
  expect_null(state$error)
  expect_equal(state$reply, answer)
})
