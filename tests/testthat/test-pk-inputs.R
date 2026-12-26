event_columns <- function() {
  data.frame(
    ID = 1, TIME = 0:3, AMT = c(50, NA, NA, NA),
    CONC = c(NA, 8, 6, 3), WGT = 75
  )
}

test_that("event derivation requires mutually exclusive finite values", {
  x <- event_columns()
  f <- run_nmpk_checks(x)
  ds <- attr(f, "dataset")
  expect_equal(ds$data$EVID, c(1, 0, 0, 0))
  expect_equal(ds$derived, c("EVID", "MDV"))
  expect_identical(ds$raw, tibble::as_tibble(x))
  expect_equal(ds$data$WT, x$WGT)
  core <- attr(f, "results")[["CORE-STRUCT-001"]]
  expect_equal(core$status, "flag")
  expect_setequal(core$summary_table$variable, c("EVID", "MDV"))
  expect_true("derived: EVID" %in% export_run_info(f)$item)
  expect_false("EVID" %in% names(prepare_dataset(x, character())$data))
  for (v in c("bad", "0", "3")) {
    z <- x
    z$AMT[2] <- v
    expect_false("EVID" %in% prepare_dataset(z)$derived)
  }
  x$CONC[2] <- NA
  expect_false("EVID" %in% prepare_dataset(x)$derived)
  x <- event_columns()
  x$MDV <- 0
  expect_false("EVID" %in% prepare_dataset(x)$derived)
  x$EVID <- NA_integer_
  expect_false("EVID" %in% prepare_dataset(x)$derived)
})

test_that("common aliases have lower priority than canonical names", {
  m <- guess_mapping(c("ID", "TIME", "DOSE", "CP", "WGT"))
  expect_equal(unname(m[c("AMT", "DV", "WT")]), c("DOSE", "CP", "WGT"))
  expect_equal(unname(guess_mapping(c("DV", "CP", "CONC"))["DV"]), "DV")
  expect_false("DV" %in% names(guess_mapping(c("ID", "Y"))))
  expect_false("PLANAMT" %in% names(guess_mapping(c("AMT", "DOS", "DOSEP"))))
  expect_equal(unname(guess_mapping(c("ID", "TIME", "AMT", "Y"))["DV"]), "Y")
})

test_that("PK selection preserves source row numbers", {
  x <- event_columns()
  x$YTYPE <- c(NA, 2, 1, 1)
  expect_false("EVID" %in% prepare_dataset(x)$derived)
  f <- run_nmpk_checks(x, pk_ytype = "1")
  ds <- attr(f, "dataset")
  expect_equal(ds$data$.rowid, c(1, 3, 4))
  expect_equal(ds$data$DV, c(NA, 6, 3))
  expect_equal(add_review_columns(ds$data)$.rowid, c(1, 3, 4))
  expect_equal(nrow(ds$raw), 4)
  expect_true("PK YTYPE" %in% export_run_info(f)$item)
  expect_error(run_nmpk_checks(x, pk_ytype = "3"), "YTYPE")
  x$EVID <- c(1, 0, 0, 2)
  x$CONC[4] <- 0
  x$YTYPE[4] <- 2
  expect_equal(prepare_dataset(x, pk_ytype = 1)$data$.rowid, c(1, 3, 4))
  x$YTYPE[3] <- NA
  expect_error(run_nmpk_checks(x, pk_ytype = 2), "YTYPE")
})

test_that("a dosing YTYPE placeholder is never a selectable endpoint", {
  x <- event_columns()
  x$YTYPE <- c(0, 1, 1, 1)
  ds <- prepare_dataset(x)
  expect_equal(ds$derived, c("EVID", "MDV"))
  expect_equal(ds$data$.rowid, 1:4)
  expect_error(run_nmpk_checks(x, pk_ytype = 0), "observed YTYPE")
  shiny::testServer(mod_data_upload_server, {
    load_data(x, "single.csv")
    session$flushReact()
    expect_equal(outcome_types(), "1")
    expect_true(mapping_ok())
    y <- x
    y$YTYPE[2] <- 2
    load_data(y, "mixed.csv")
    session$flushReact()
    expect_setequal(outcome_types(), c("1", "2"))
    expect_false(mapping_ok())
    session$setInputs(pk_ytype = "1", confirm = 1)
    expect_equal(confirmed()$data$.rowid, c(1, 3, 4))
  })
})

test_that("back-transformation only applies to measured observations", {
  x <- event_columns()
  x$EVID <- c(1, 0, 0, 0)
  x$MDV <- c(1, 0, 0, 1)
  x$CONC <- c(0, -1, 0, 0)
  ds <- prepare_dataset(x, dv_scale = "log")
  expect_equal(ds$data$DV, c(0, exp(-1), 1, 0))
  expect_equal(ds$raw$CONC, x$CONC)
  expect_equal(prepare_dataset(x)$data$DV, x$CONC)
  expect_equal(prepare_dataset(x, dv_scale = "log10")$data$DV, c(0, 0.1, 1, 0))
  x$BLQ <- c(0, 1, 0, 0)
  expect_equal(prepare_dataset(x, dv_scale = "log")$data$DV, c(0, -1, 1, 0))
  x$CONC[3] <- 999
  expect_error(prepare_dataset(x, dv_scale = "log"), "range")
})

test_that("the report highlights source rows after endpoint selection", {
  x <- event_columns()
  x$YTYPE <- c(NA, 2, 1, 1)
  x$TAD <- c(NA, NA, 2, 5)
  f <- run_nmpk_checks(x, pk_ytype = 1)
  hits <- attr(f, "results")["CORE-TIME-005"]
  exported <- export_flagged_records(f)
  row <- exported[exported$check_id == "CORE-TIME-005", ]
  expect_equal(row$dataset_row, "4")
  expect_equal(row$CONC, "3")
  expect_equal(row$expected_tad, "3")
  marked <- NULL
  local_mocked_bindings(report_plot = function(plot, ...) {
    marked <<- plot$data$dv[plot$data$flagged]
    NULL
  })
  report_overview(attr(f, "dataset")$data, hits)
  expect_equal(marked, 3)
})

test_that("Shiny requests confirmation after a change to the PK input", {
  shiny::testServer(mod_data_upload_server, {
    x <- event_columns()
    x$YTYPE <- c(NA, 2, 1, 1)
    load_data(x, "pkpd.csv")
    session$flushReact()
    expect_false(mapping_ok())
    session$setInputs(pk_ytype = "1", dv_scale = "linear")
    expect_true(mapping_ok())
    session$setInputs(confirm = 1)
    expect_equal(confirmed()$data$.rowid, c(1, 3, 4))
    expect_false(pending())
    session$setInputs(dv_scale = "log")
    expect_true(pending())
    session$setInputs(confirm = 2)
    expect_false(pending())
    expect_equal(confirmed()$data$DV, exp(c(NA, 6, 3)))
  })
})
