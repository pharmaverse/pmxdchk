test_that("confirming a mapping onto an existing column name does not fail", {
  shiny::testServer(mod_data_upload_server, {
    session$setInputs(example_clean = 1)
    session$setInputs(
      map_ID = "USUBJIDN", map_TIME = "AFRLT", map_EVID = "EVID",
      map_MDV = "MDV", map_DV = "AVAL", map_AMT = "AMT"
    )
    expect_no_warning(session$setInputs(confirm = 1))
    expect_equal(confirmed()$data$DV, pmxdchk::adppk_example$AVAL)
  })
})

test_that("the upload size limit is raised while the app runs", {
  old <- options(shiny.maxRequestSize = NULL)
  on.exit(options(old))
  at_stop <- NULL
  local_mocked_bindings(onStop = function(fun, ...) at_stop <<- fun)

  run_app()$onStart()
  expect_gte(getOption("shiny.maxRequestSize"), 100 * 1024^2)
  at_stop()
  expect_null(getOption("shiny.maxRequestSize"))

  # A limit the user set is left alone, and so is their own onStart.
  options(shiny.maxRequestSize = 1)
  at_stop <- NULL
  started <- FALSE
  run_app(onStart = function() started <<- TRUE)$onStart()
  expect_equal(getOption("shiny.maxRequestSize"), 1)
  expect_null(at_stop)
  expect_true(started)
})

test_that("the app does not run checks with an empty threshold", {
  shiny::testServer(app_server, {
    session$setInputs(`upload-example_clean` = 1)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(`settings-outlier_nmad` = NA)
    session$setInputs(run_data = 1)
    expect_null(results_rv())
    session$setInputs(`settings-outlier_nmad` = 5)
    session$setInputs(run_data = 2)
    expect_s3_class(results_rv(), "tbl_df")
  })
})

test_that("the app does not run checks with a threshold below its minimum", {
  shiny::testServer(app_server, {
    session$setInputs(`upload-example_clean` = 1)
    session$setInputs(`upload-confirm` = 1)
    session$setInputs(`settings-outlier_nmad` = 0)
    session$setInputs(run_data = 1)
    expect_null(results_rv())
  })
})

test_that("the data preview filter searches the whole dataset", {
  ids <- pmxdchk::adppk_example$USUBJID
  target <- ids[length(ids)]
  expect_false(target %in% ids[1:500])
  shiny::testServer(mod_data_upload_server, {
    session$setInputs(example_clean = 1)
    expect_equal(nrow(preview_data()), 500)
    session$setInputs(filter_col = "USUBJID", filter_val = target)
    expect_gt(nrow(preview_data()), 0)
    expect_true(all(preview_data()$USUBJID == target))
  })
})

test_that("the upload module returns the dataset as it was uploaded", {
  shiny::testServer(mod_data_upload_server, {
    session$setInputs(example_clean = 1)
    session$setInputs(confirm = 1)
    expect_named(confirmed()$raw, names(pmxdchk::adppk_example))
    expect_true("TIME" %in% names(confirmed()$data))
  })
})

test_that("triage decisions survive a re-run that leaves the finding as is", {
  data <- make_clean_nmpk()
  data$AMT[1] <- 0
  run <- function(n) {
    run_nmpk_checks(data, thresholds = list(min_quantifiable_n = n))
  }
  results <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_findings_server,
    args = list(results_r = results),
    {
      results(run(4))
      session$flushReact()
      selected("CORE-DOSE-001")
      session$setInputs(state = "reject", comment = "placebo run-in")
      selected("CORE-OBS-006")
      session$setInputs(state = "accept", comment = "ask the programmer")

      results(run(5)) # CORE-OBS-006 now reports another cutoff
      session$flushReact()
      expect_equal(states(), c("CORE-DOSE-001" = "reject"))
      expect_equal(comments()[["CORE-OBS-006"]], "ask the programmer")

      results(NULL) # another dataset
      session$flushReact()
      expect_length(states(), 0)
      expect_length(comments(), 0)
    }
  )
})

test_that("the settings return every threshold, percentages as fractions", {
  shiny::testServer(mod_settings_server, {
    expect_equal(session$returned(), default_thresholds())
    session$setInputs(predose_cmax_frac = 10, study_median_fold = 3)
    expect_equal(session$returned()$predose_cmax_frac, 0.1)
    expect_equal(session$returned()$study_median_fold, 3)
    expect_equal(session$returned()$outlier_nmad, 5)
  })
})

test_that("the upload module takes the covariates and unmapped columns", {
  guess <- guess_mapping(names(pmxdchk::adppk_example))
  shiny::testServer(mod_data_upload_server, {
    session$setInputs(example_clean = 1)
    for (variable in names(guess)) {
      do.call(
        session$setInputs,
        stats::setNames(list(guess[[variable]]), paste0("map_", variable))
      )
    }
    # II is a column of the file, but is mapped to nothing.
    session$setInputs(map_II = "")
    session$setInputs(
      cov_continuous = c("AGE", "WT", "HTBL"), cov_categorical = "SEX",
      cov_time_varying = character()
    )
    session$setInputs(confirm = 1)
    dataset <- confirmed()
    expect_false("II" %in% names(dataset$data))
    expect_true("II_original" %in% names(dataset$data))
    expect_equal(dataset$covariates$continuous, c("AGE", "WT", "HTBL"))
    expect_equal(dataset$covariates$categorical, "SEX")
  })
})

test_that("a decision can be made for one subject of a finding", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1 & data$ID %in% 1:3] <- 0
  results <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_findings_server,
    args = list(results_r = results),
    {
      results(run_nmpk_checks(data))
      session$flushReact()
      selected("CORE-DOSE-001")
      session$setInputs(state = "accept", subject = "2")
      session$setInputs(subject_reject = 1)
      expect_equal(subject_states()$ID, "2")
      expect_equal(subject_states()$triage_state, "reject")

      decisions <- read.csv(output$dl_subjects, colClasses = "character")
      dose <- decisions[decisions$check_id == "CORE-DOSE-001", ]
      expect_equal(dose$triage_state, c("accept", "reject", "accept"))

      session$setInputs(subject_accept = 1)
      expect_equal(subject_states()$triage_state, "accept")
      session$setInputs(subject_clear = 1)
      expect_equal(nrow(subject_states()), 0)
    }
  )
})

test_that("a mapping changed after it was confirmed is reported as pending", {
  guess <- guess_mapping(names(pmxdchk::adppk_example))
  shiny::testServer(mod_data_upload_server, {
    session$setInputs(example_clean = 1)
    for (variable in names(guess)) {
      do.call(
        session$setInputs,
        stats::setNames(list(guess[[variable]]), paste0("map_", variable))
      )
    }
    expect_false(pending())
    session$setInputs(confirm = 1)
    expect_false(pending())
    session$setInputs(map_NTIME = "NPRLT")
    expect_true(pending())
    session$setInputs(confirm = 2)
    expect_false(pending())
    expect_equal(confirmed()$mapping[["NTIME"]], "NPRLT")
  })
})

test_that("the findings open on the first one to review", {
  data <- make_clean_nmpk()
  data$AMT[1] <- 0
  results <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_findings_server,
    args = list(results_r = results),
    {
      results(run_nmpk_checks(data))
      session$flushReact()
      expect_equal(selected(), "CORE-DOSE-001")

      # A check that passed is listed under "All" only.
      session$setInputs(show = "all")
      selected("CORE-STRUCT-001")
      session$setInputs(show = "review")
      expect_equal(selected(), "CORE-DOSE-001")

      results(run_nmpk_checks(make_clean_nmpk()))
      session$flushReact()
      expect_null(selected())
    }
  )
})

test_that("a finding offers its subjects where choosing one shows something", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1 & data$ID == 1] <- 0
  data$AGE[data$ID == 2] <- 900
  results <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_findings_server,
    args = list(results_r = results),
    {
      results(run_nmpk_checks(data))
      session$flushReact()
      # One subject and a profile: nothing to step through.
      selected("CORE-DOSE-001")
      session$flushReact()
      expect_match(output$detail_body$html, "Affected subject", fixed = TRUE)
      expect_no_match(output$detail_body$html, "prev_subject", fixed = TRUE)
      # One subject and no profile: nothing to choose.
      selected("CORE-COV-005")
      session$flushReact()
      expect_no_match(output$detail_body$html, "Affected subject", fixed = TRUE)

      data$AGE[data$ID == 3] <- 950
      results(run_nmpk_checks(data))
      session$flushReact()
      selected("CORE-COV-005")
      session$setInputs(subject = "3")
      expect_match(output$detail_body$html, "prev_subject", fixed = TRUE)
      expect_match(output$subject_rows, "950", fixed = TRUE)
      expect_no_match(output$subject_rows, "900", fixed = TRUE)
    }
  )
})
