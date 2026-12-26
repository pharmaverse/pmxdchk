test_that("preview permission follows provenance, mapping and thresholds", {
  provider <- structure(
    list(
      version = 1L, mode = "preview", scope = "summary",
      review = function(evidence) {
        list(explanation = "Demo", next_step = "Verify", draft_query = "Ask")
      }
    ),
    class = "pmxdchk_assistant"
  )
  shiny::testServer(run_app(assistant = provider), {
    can_preview <- function() output[["findings-assistant-available"]]
    is_open <- function() output[["findings-assistant-open"]]
    session$setInputs(`upload-example_issues` = 1)
    session$setInputs(`upload-confirm` = 1)
    expect_false(can_preview())
    session$setInputs(run_data = 1)
    expect_true(can_preview())
    session$setInputs(`findings-assistant-review` = 1)
    expect_true(is_open())
    session$setInputs(`settings-outlier_nmad` = 4)
    expect_false(can_preview())
    expect_false(is_open())
    session$setInputs(run_data = 2)
    expect_false(can_preview())
    session$setInputs(`settings-outlier_nmad` = 5)
    expect_false(can_preview())
    session$setInputs(run_data = 3)
    expect_true(can_preview())
    session$setInputs(`settings-outlier_nmad` = 5 + 1e-10)
    session$setInputs(run_data = 4)
    session$setInputs(`settings-outlier_nmad` = 5)
    expect_false(can_preview())
    session$setInputs(run_data = 5)
    expect_true(can_preview())
    session$setInputs(`upload-map_NTIME` = "NPRLT")
    expect_false(can_preview())
    session$setInputs(`upload-example_clean` = 1)
    session$setInputs(`upload-confirm` = 2, assistant_enabled = TRUE)
    session$setInputs(run_data = 6)
    expect_false(can_preview())
  })
})

test_that("a matching upload or edited example is not the preset", {
  shiny::testServer(mod_data_upload_server, {
    session$setInputs(example_issues = 1)
    session$setInputs(confirm = 1)
    expect_true(original_example())
    name <- loaded()$name
    data <- loaded()$data
    session$setInputs(
      cov_continuous = "WT", cov_categorical = "SEX",
      cov_time_varying = character()
    )
    expect_false(original_example())
    session$setInputs(confirm = 2)
    expect_false(pending())
    expect_false(original_example())
    load_data(data, name)
    cov <- cov_guess()
    session$setInputs(
      cov_continuous = cov$continuous, cov_categorical = cov$categorical,
      cov_time_varying = cov$time_varying
    )
    session$setInputs(confirm = 3)
    expect_identical(confirmed()$name, name)
    expect_false(original_example())
  })
})

test_that("the offline mock needs a per-session opt-in and current results", {
  provider <- structure(
    list(
      version = 1L, mode = "mock", scope = "summary",
      review = function(evidence) {
        list(explanation = "Local", next_step = "Verify", draft_query = "Ask")
      }
    ),
    class = "pmxdchk_assistant"
  )
  shiny::testServer(run_app(assistant = provider), {
    available <- function() output[["findings-assistant-available"]]
    session$setInputs(`upload-example_clean` = 1)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(run_data = 1)
    expect_false(available())
    session$setInputs(assistant_enabled = TRUE)
    expect_true(available())
    session$setInputs(`settings-outlier_nmad` = 4)
    expect_false(available())
    session$setInputs(run_data = 2)
    expect_true(available())
    session$setInputs(assistant_enabled = FALSE)
    expect_false(available())
  })
})
