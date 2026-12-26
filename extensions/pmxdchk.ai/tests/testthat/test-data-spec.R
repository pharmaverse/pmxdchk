dictionary <- function() {
  data.frame(
    Dataset = c("ADPPK", "ADPPK", "ADSL"),
    Variable = c("ROW", "ARM", "USUBJID"),
    "Data Type" = c("integer", "Text", "char"),
    Order = c(1, 2, 1), Length = c(8, 2, 15),
    Mandatory = "Yes", Method = "Not a rule", check.names = FALSE
  )
}

dataset_dictionary <- function() {
  data.frame(
    Dataset = c("ADPPK", "ADSL"), "Key Variables" = c("ROW, ARM", "USUBJID"),
    check.names = FALSE
  )
}

test_that("local specs require dataset selection and never call AI", {
  testthat::local_mocked_bindings(send_chat = function(...) stop("No network"))
  spec <- dictionary()
  meta <- dataset_dictionary()
  x <- parse_data_spec(spec, datasets = meta)
  expect_equal(x$datasets, c("ADPPK", "ADSL"))
  expect_null(x$document)
  expect_equal(nrow(x$proposals), 0)
  expect_error(parse_data_spec(spec, "MISSING"), "dataset")
  x <- parse_data_spec(spec, "ADPPK", meta)
  p <- x$proposals
  expect_equal(nrow(p), 6L)
  expect_equal(nrow(x$review), 0)
  expect_equal(p$values[p$kind == "type"], c("numeric", "character"))
  expect_equal(p$field[p$kind == "length"], "ARM")
  expect_equal(p$group[p$kind == "key"], "ROW;ARM")
  expect_equal(p$values[p$kind == "position"], c("1", "2"))
  expect_false(any(grepl("USUBJID|Not a rule", x$document$text)))
  expect_true(all(grepl("ADPPK", p$quote)))
  expect_match(p$location[p$kind == "key"], "Datasets")
  expect_true(all(p$origin == "Local spec"))
  f <- pmxdchk::run_nmpk_checks(study_data())
  approved <- confirm_study_rules(
    p, which(p$kind != "position"), "QA", x$document
  )
  expect_true(all(run_enhanced_checks(f, approved)$status == "pass"))
  x$document$text[1] <- "changed"
  expect_error(confirm_study_rules(p, 2, "QA", x$document), "changed|quote")
})

test_that("bad keys, duplicate names and order gaps are held", {
  spec <- dictionary()
  spec$Order[2] <- 4L
  meta <- dataset_dictionary()
  meta[[2]][1] <- "ROW, PARAMCD, AVISITN"
  x <- parse_data_spec(spec, "ADPPK", meta)
  expect_false(any(x$proposals$kind %in% c("key", "position")))
  expect_equal(nrow(x$proposals), 3)
  expect_true(any(grepl("PARAMCD.*AVISITN", x$review$reason)))
  expect_true(any(grepl("order", x$review$reason, ignore.case = TRUE)))
  spec$Variable[1] <- "arm"
  x <- parse_data_spec(spec, "ADPPK", meta)
  expect_equal(nrow(x$proposals), 0)
  expect_true(any(grepl("Duplicate", x$review$reason)))
  repeated <- parse_data_spec(dictionary(), "ADSL", rbind(meta, meta))
  expect_equal(nrow(repeated$proposals), 3)
})

test_that("delimited specs preserve quotes and reject ambiguous headers", {
  spec <- data.frame(
    "Variable Name" = c("ARM", "ROW"), Type = c("char", "num"),
    Length = c(3, 8), Label = "A, B", check.names = FALSE
  )
  file <- tempfile(fileext = ".csv")
  readr::write_csv(spec, file)
  a <- parse_data_spec(file)
  expect_equal(nrow(a$proposals), 3L)
  expect_match(a$document$location[1], "row 2")
  readr::write_tsv(spec, file)
  b <- parse_data_spec(file, format = "tsv")
  expect_equal(b$proposals$values, a$proposals$values)
  expect_error(parse_data_spec(transform(spec, Variable = "ID")), "Ambiguous")
  expect_error(parse_data_spec(data.frame(Description = "rule")), "Variable")
  expect_error(parse_data_spec("https://example.com/study.csv"), "local")
  expect_error(parse_data_spec(file, format = "pdf"), "XLSX")
  x <- parse_data_spec(data.frame(
    Variable = c("ID", "BAD NAME", "DV"),
    Type = c("text", "text", "date"), Length = c(-1, 2, 8)
  ))
  expect_equal(x$proposals$kind, "type")
  expect_setequal(x$review$line, 1:3)
})

test_that("spec keys and types use raw storage before mapping", {
  d <- transform(study_data(), DATE = as.Date("2020-01-01"), SUBJECT = 1:6)
  f <- pmxdchk::run_nmpk_checks(d, mapping = c(ID = "SUBJECT"))
  spec <- data.frame(
    Dataset = "ADPPK", Variable = c("ID", "DATE"), Type = "num"
  )
  meta <- data.frame(Dataset = "ADPPK", KeyVariables = "ID")
  x <- parse_data_spec(spec, datasets = meta)
  a <- confirm_study_rules(x$proposals, 1:3, "QA", x$document)
  result <- run_enhanced_checks(f, a)
  expect_equal(result$status[result$kind == "key"], "flag")
  expect_equal(result$status[result$field == "DATE"], "pass")
  expect_equal(test_rule("type", "numeric", "DATE", data = d)$status, "flag")
})

test_that("missing types do not block independent positions", {
  spec <- data.frame(Variable = c("ID", "ARM"), Length = c(8, 4), Order = 1:2)
  x <- parse_data_spec(spec)
  expect_equal(x$proposals$kind, rep("position", 2))
  expect_setequal(x$review$line, 1:2)
  spec$Order[2] <- 7
  x <- parse_data_spec(spec)
  expect_equal(x$review$line[grepl("order", x$review$reason)], 2)
  expect_equal(nrow(x$proposals), 0L)
  expect_error(parse_data_spec(data.frame(
    Variable = paste0("X", 1:501),
    Type = "num"
  )), "500 variables")
})

test_that("dataset keys require a named dataset", {
  x <- parse_data_spec(data.frame(Variable = "ROW", Type = "numeric"),
    datasets = dataset_dictionary()
  )
  expect_false("key" %in% x$proposals$kind)
  expect_match(x$review$reason, "dataset")
})

test_that("XLSX reads Variables and Datasets instead of the first worksheet", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  path <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(
    Cover = data.frame(label = "Cover page"), Variables = dictionary(),
    Datasets = dataset_dictionary()
  ), path)
  x <- parse_data_spec(path, "ADPPK")
  expect_equal(nrow(x$proposals), 6)
  expect_match(x$document$location[1], "Variables.*row 2")
  expect_error(parse_data_spec(path, sheet = "Other"), "worksheet")
})
