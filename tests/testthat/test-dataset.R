test_that("prepare_dataset maps, converts, and numbers the records once", {
  raw <- make_clean_nmpk()
  names(raw)[names(raw) == "TIME"] <- "AFRLT"
  raw$DV <- as.character(raw$DV)
  raw$DV[2] <- "BLQ"
  raw$EVID <- as.character(raw$EVID)
  dataset <- prepare_dataset(raw, c(TIME = "AFRLT"), "study1.csv")

  expect_s3_class(dataset, "pmxdchk_dataset")
  expect_true("TIME" %in% names(dataset$data))
  expect_type(dataset$data$DV, "double")
  expect_type(dataset$data$EVID, "double")
  expect_true(is.na(dataset$data$DV[2]))
  expect_equal(dataset$data$.rowid, seq_len(nrow(raw)))
  expect_equal(dataset$unparsable, c(DV = 1L))
  expect_identical(dataset$raw, raw)
  expect_equal(dataset$mapping, c(TIME = "AFRLT"))
  expect_equal(dataset$name, "study1.csv")
  expect_identical(prepare_dataset(dataset), dataset)
})

test_that("prepare_dataset leaves the subject identifier as it is", {
  raw <- make_clean_nmpk()
  raw$ID <- paste0("S", raw$ID)
  dataset <- prepare_dataset(raw)
  expect_equal(dataset$data$ID, raw$ID)
  expect_equal(dataset$unparsable, c(ID = nrow(raw)))
})

test_that("findings carry the dataset they were produced from", {
  raw <- make_clean_nmpk()
  names(raw)[names(raw) == "TIME"] <- "AFRLT"
  findings <- run_nmpk_checks(raw, mapping = c(TIME = "AFRLT"))
  dataset <- attr(findings, "dataset")
  expect_equal(dataset$name, "raw")
  expect_equal(dataset$mapping, c(TIME = "AFRLT"))
  expect_named(dataset$raw, names(raw))

  # A prepared dataset is checked as it is.
  again <- run_nmpk_checks(dataset)
  expect_equal(again$status, findings$status)
  expect_identical(attr(again, "dataset"), dataset)
})

test_that("is_dose and is_obs treat a missing EVID as neither", {
  evid <- c(0, 1, 2, 3, 4, NA)
  expect_equal(is_dose(evid), c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(is_obs(evid), c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})
