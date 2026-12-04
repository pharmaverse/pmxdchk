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

test_that("the mapping is guessed unless it is given", {
  raw <- make_clean_nmpk()
  names(raw)[names(raw) == "TIME"] <- "AFRLT"
  raw$BLQFL <- "N"
  raw$ALLOQ <- 1

  guessed <- prepare_dataset(raw)
  expect_equal(guessed$mapping[c("TIME", "BLQ", "LLOQ")],
    c(TIME = "AFRLT", BLQ = "BLQFL", LLOQ = "ALLOQ")
  )
  expect_true(all(c("TIME", "BLQ", "LLOQ") %in% names(guessed$data)))

  as_is <- prepare_dataset(raw, mapping = character())
  expect_false("TIME" %in% names(as_is$data))
  expect_length(as_is$mapping, 0)
})

test_that("a column whose canonical name must not be used is set aside", {
  raw <- make_clean_nmpk()
  raw$RATE <- -99 # not an infusion rate
  dataset <- prepare_dataset(raw, c(ID = "ID", TIME = "TIME"), ignore = "RATE")
  expect_false("RATE" %in% names(dataset$data))
  expect_equal(dataset$data$RATE_original, raw$RATE)
})

test_that("covariates are guessed, or taken as stated", {
  data <- make_multidose_nmpk()
  data$SITE <- data$ID %% 2
  data$HR <- 60 + data$TIME # varies within every subject

  guessed <- prepare_dataset(data)$covariates
  expect_equal(guessed$continuous, c("AGE", "WT"))
  expect_equal(guessed$categorical, "SEX")
  expect_equal(guessed$time_varying, character())

  stated <- prepare_dataset(
    data,
    covariates = list(
      continuous = c("AGE", "HR", "NOT_THERE"),
      categorical = c("SEX", "SITE"), time_varying = c("HR", "SEX")
    )
  )
  expect_equal(stated$covariates$continuous, c("AGE", "HR"))
  expect_equal(stated$covariates$categorical, c("SEX", "SITE"))
  expect_equal(stated$covariates$time_varying, "HR")
  expect_equal(covariates(stated$data), stated$covariates)
})

test_that("stated covariates decide what the covariate checks look at", {
  data <- make_multidose_nmpk()
  data$SITE <- data$ID %% 2
  data$SITE[data$ID == 1][2] <- 9 # inconsistent within subject 1
  data$WT[data$ID == 2] <- NA

  guessed <- run_nmpk_checks(data)
  status <- stats::setNames(guessed$status, guessed$check_id)
  expect_equal(status[["CORE-COV-001"]], "pass") # SITE is not looked at
  expect_equal(status[["CORE-STRUCT-006"]], "flag") # WT is missing

  stated <- run_nmpk_checks(
    data,
    covariates = list(continuous = "AGE", categorical = c("SEX", "SITE"))
  )
  status <- stats::setNames(stated$status, stated$check_id)
  expect_equal(status[["CORE-COV-001"]], "flag")
  expect_equal(status[["CORE-STRUCT-006"]], "pass") # WT is not a covariate
})
