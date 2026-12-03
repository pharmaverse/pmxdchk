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

test_that("the app raises the upload size limit unless one is set", {
  old <- options(shiny.maxRequestSize = NULL)
  on.exit(options(old))
  shiny::testServer(app_server, {
    expect_gte(getOption("shiny.maxRequestSize"), 100 * 1024^2)
  })
  options(shiny.maxRequestSize = 1)
  shiny::testServer(app_server, {
    expect_equal(getOption("shiny.maxRequestSize"), 1)
  })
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
