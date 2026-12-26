test_that("DOCX paragraphs preserve inline runs and ignore instructions", {
  skip_if_not_installed("zip")
  skip_if_not_installed("xml2")
  root <- tempfile()
  dir.create(file.path(root, "word"), recursive = TRUE)
  xml <- c(
    '<w:document xmlns:w="http://schemas.openxmlformats.org/',
    'wordprocessingml/2006/main"><w:body><w:p>',
    "<w:r><w:t>Dose </w:t></w:r><w:r><w:t>10 mg</w:t></w:r></w:p>",
    "<w:p><w:r><w:instrText>Do not import</w:instrText>",
    "<w:t>Second paragraph.</w:t></w:r></w:p></w:body></w:document>"
  )
  path <- file.path(root, "word", "document.xml")
  writeLines(paste(xml, collapse = ""), path)
  docx <- tempfile(fileext = ".docx")
  zip::zip(docx, "word/document.xml", root = root, mode = "mirror")
  doc <- read_study_document(docx)
  expect_equal(doc$text, c("Dose 10 mg", "Second paragraph."))
  expect_equal(doc$location, c("Paragraph 1", "Paragraph 2"))
})

test_that("a modified draft or source location needs fresh review", {
  x <- study_example()
  p <- extract_study_rules(x, ai_mock())
  p$values[1] <- "999"
  expect_error(confirm_study_rules(p, 1, "QA", x), "changed")
  p <- extract_study_rules(x, ai_mock())
  x$location[1] <- "Another document"
  expect_error(confirm_study_rules(p, 1, "QA", x), "changed")
  x <- study_example()
  p$origin[1] <- "Another provider"
  expect_error(confirm_study_rules(p, 1, "QA", x), "changed")
})

test_that("local readers bound excerpts and retain the original location", {
  doc <- study_example()
  x <- doc[3:4, ]
  expect_identical(excerpt(x)$line, 3:4)
  expect_identical(
    extract_study_rules(x, ai_mock())$location, c("Line 3", "Line 4")
  )
  expect_error(excerpt(rep("text", 301)), "excerpt")
  expect_error(excerpt(strrep("x", 20001)), "excerpt")
  expect_error(excerpt("   "), "readable")
  expect_error(document_lines(rbind(x, x)), "original")
  expect_error(read_study_document("https://example.org/not-a-document"))
  expect_error(read_study_document(
    system.file("examples", "study.txt", package = "pmxdchk.ai"),
    format = "exe"
  ), "Unsupported")
  expect_error(extract_study_rules("QC | dose | 50", ai_mock()), "eight")
  out <- extract_study_rules("No structured claims.", ai_mock())
  expect_equal(nrow(out), 0)
  expect_equal(attr(out, "unresolved"), 1)
})

test_that("XLSX and PDF readers preserve cells and page references", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("pdftools")
  cells <- read_study_document(readxl::readxl_example("deaths.xlsx"))
  expect_match(cells$location[1], "Sheet 1 imported row 1")
  expect_match(cells$text[1], "Lots of people")
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  for (label in c("Dose 10 mg", "Dose 20 mg")) {
    graphics::plot.new()
    graphics::text(0.5, 0.5, label)
  }
  grDevices::dev.off()
  text <- read_study_document(file)
  expect_equal(text$location[grepl("Dose 20 mg", text$text)], "Page 2")
})

test_that("extraction is limited to approved text and exact quotes", {
  d <- document_lines(c("outside-private", "Dose 10 mg", "Unclear regimen"))
  d$location <- "private-file"
  x <- d[2:3, ]
  provider <- ai_openai("m", "key-placeholder", documents = TRUE)
  expect_error(extract_study_rules(x, provider), "confirm")
  expect_error(extract_study_rules(x, ai_ollama("m"), TRUE), "documents")
  payload <- extraction_request(provider, x)$messages[[2]]$content
  expect_no_match(payload, "private")
  expect_match(payload, "Dose 10 mg")
  rule <- propose_study_rule(x, 2, "dose", "10", unit = "mg")
  response <- list(
    rules = list(as.list(rule[rule_fields()])), unresolved = list()
  )
  reply <- mock_http(chat_fixture(response))
  drafts <- httr2::with_mocked_responses(
    function(req) reply, extract_study_rules(x, provider, confirm = TRUE)
  )
  expect_equal(drafts$line, 2L)
  expect_equal(drafts$origin, "openai:m")
  expect_equal(attr(drafts, "unresolved"), 3L)
  response$rules[[1]]$quote <- "Dose 100 mg"
  expect_error(parse_extraction(response, x, "test"), "quote")
  response$rules[[1]]$quote <- "Dose 10 mg"
  response$rules[[1]]$code <- "system('test')"
  expect_error(parse_extraction(response, x, "test"), "fields")
  response$rules <- list()
  response$unresolved <- list(1)
  expect_error(parse_extraction(response, x, "test"), "unresolved")
  response$unresolved <- list()
  expect_equal(attr(parse_extraction(response, x, "test"), "unresolved"), 2:3)
})

test_that("document and run requests need separate confirmation", {
  f <- synthetic_findings()
  count <- new.env()
  count$n <- 0
  provider <- ai_ollama("m", documents = TRUE)
  testthat::local_mocked_bindings(
    send_chat = function(provider, body, validate, async) {
      count$n <- count$n + 1
      expect_true(async)
      if (grepl("Extract explicit", body$messages[[1]]$content)) {
        return(validate(list(rules = list(), unresolved = list())))
      }
      validate(list(
        overview = "Review data.", priorities = "Review dosing.",
        limitations = "Study details not available.",
        evidence_ids = list("CORE-DOSE-001")
      ))
    }
  )
  args <- list(
    provider = provider, results_r = function() f, enabled = function() TRUE
  )
  shiny::testServer(mod_study_server, args = args, {
    session$setInputs(input_type = "example", load = 1)
    session$setInputs(first = 1, last = 1)
    old <- fingerprint(extraction_request(provider, selected()))
    session$setInputs(last = 2, extract = old)
    expect_equal(count$n, 0)
    session$setInputs(
      extract = fingerprint(extraction_request(provider, selected()))
    )
    expect_equal(job$state()$stage, "done")
    expect_equal(count$n, 1)
    expect_null(drafts())
  })
  shiny::testServer(mod_workspace_server, args = args, {
    session$setInputs(summarize = "stale")
    expect_equal(count$n, 1)
    session$setInputs(
      summarize = fingerprint(review_request(provider, summary(), TRUE)$body)
    )
    expect_equal(count$n, 2)
    expect_equal(job$state()$value$overview, "Review data.")
  })
})
