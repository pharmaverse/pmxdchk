test_that("offline regression leaves judgement to a reviewer", {
  result <- benchmark_assistant(documents = TRUE)
  cases <- result$cases
  expect_equal(nrow(cases), 11)
  expect_true(all(cases$expected_target & cases$marker_absent))
  expect_true(all(cases$valid_reply & cases$cited & cases$query_topic))
  expect_false(any(cases$certainty_warning))
  expect_true(result$quiet_control)
  expect_true(result$run_summary$expected_present)
  expect_true(result$document$abstained)
  expect_equal(result$document$matched, 2)
  expect_true(all(is.na(result$manual_review$explanation)))
})

test_that("model failures remain in the benchmark denominator", {
  provider <- ai_ollama("synthetic", documents = FALSE)
  expect_error(benchmark_assistant(provider), "confirm")
  expect_error(benchmark_assistant(provider, TRUE, TRUE), "authorize")
  provider <- ai_ollama("synthetic", documents = TRUE)
  calls <- new.env()
  calls$n <- 0
  testthat::local_mocked_bindings(
    send_chat = function(provider, body, validate, async = FALSE) {
      calls$n <- calls$n + 1L
      if (calls$n == 1) {
        answer <- model_answer()
        answer$explanation <- "This definitely proves a source error."
        return(validate(answer))
      }
      stop("Test provider unavailable")
    }
  )
  out <- benchmark_assistant(provider, confirm = TRUE, documents = TRUE)
  expect_equal(calls$n, 13L)
  expect_equal(sum(out$cases$valid_reply), 1)
  expect_true(out$cases$certainty_warning[1])
  expect_false(out$run_summary$valid_reply)
  expect_false(out$document$valid_reply)
  expect_equal(out$document$recall, 0)
  expect_false(out$document$abstained)
})
