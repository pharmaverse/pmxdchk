pk_fact <- function(line = 1, time = 90, unit = "min", offset = 2,
                    event = "pk_draw") {
  list(
    event = event, line = line, time = time, unit = unit, plus_minus = offset
  )
}

fact_answer <- function(..., pending = list()) {
  list(facts = list(...), unresolved = pending)
}

test_that("the fact route sends only selected lines after document consent", {
  p <- ai_custom(
    "test", "http://127.0.0.1:1234/chat", documents = TRUE, strict = TRUE
  )
  doc <- document_lines(
    c("private", "PK draw 90 minutes (\u00b12 min)", "Other")
  )
  doc$location <- "private worksheet"
  x <- doc[2:3, ]
  expect_error(extract_study_facts(x, p), "confirm")
  expect_error(extract_study_facts(x, ai_ollama("m"), TRUE), "documents")
  expect_error(extract_study_facts(rep("a", 301), p, TRUE), "excerpt")
  request <- fact_request(p, x)
  expect_no_match(json_text(request), "private|sample_window|tolerance")
  expect_identical(request$messages[[2]]$content, json_text(excerpt(x)))
  reply <- mock_http(chat_fixture(fact_answer(pk_fact(2))))
  batch <- httr2::with_mocked_responses(
    function(req) reply, extract_study_facts(x, p, TRUE)
  )
  r <- batch$proposals
  expect_equal(r$line, 2)
  expect_identical(r$quote, x$text[1])
  expect_identical(r$location, x$location[1])
  expect_match(r$origin, "custom:test")
  expect_equal(r$unit, "minutes")
  expect_equal(batch$facts$offset_unit, "min")
  expect_equal(r$values, "90;2;2")
  expect_equal(r$group, "ID")
  expect_equal(r$tolerance, 0)
  expect_equal(batch$review$line, 3L)
  expect_s3_class(
    confirm_study_rules(r, 1, "Reviewer", x), "pmxdchk_confirmed_rules"
  )
  x$text[1] <- "PK draw 90 minutes (\u00b15 min)"
  expect_error(confirm_study_rules(r, 1, "Reviewer", x), "quote|changed")
})

test_that("offline PK facts bind numbers, units and event", {
  doc <- c(
    "PK draw in K2 EDTA tube at 1 h (+/- 0.25 hr)",
    "Vital signs at 1 h (+/- 0.5 h)", "PK draw at 2 (\u00b10.5) hours"
  )
  result <- extract_study_facts(doc)
  expect_equal(result$proposals$values, c("1;0.25;0.25", "2;0.5;0.5"))
  expect_equal(result$review$line, 2L)
  findings <- pmxdchk::run_nmpk_checks(study_data())
  expect_error(run_enhanced_checks(findings, result$proposals), "confirm")
  approved <- confirm_study_rules(
    result$proposals, 1, "Reviewer", result$document
  )
  expect_equal(run_enhanced_checks(findings, approved)$status, "review")
  expect_equal(
    run_enhanced_checks(findings, approved, c(TIME = "h"))$status, "pass"
  )
  iv <- extract_study_facts(
    "IV infusion in 0.9% saline over 2 (\u00b10.25) hours."
  )
  expect_equal(iv$proposals$values, "2")
  expect_equal(iv$proposals$tolerance, 0.25)
  expect_equal(iv$proposals$field, "DUR")
  nominal <- extract_study_facts("IV infusion over 30 minutes.")
  expect_equal(nominal$facts$time, 30)
  expect_equal(nrow(nominal$proposals), 0)
  expect_match(nominal$review$reason, "deviation")
})

test_that("invalid facts quarantine siblings and are not silently repaired", {
  lines <- document_lines(c(
    "PK draw in K2 EDTA at 90 minutes (\u00b12 min)",
    "PK draw 120 min \u00b1 5 min"
  ))
  for (bad in list(
    pk_fact(2, 120, "h", 5), pk_fact(2, 120, "min", 2),
    pk_fact(2, 5, "min", 5), pk_fact(2, 120, "min", 5, "iv_infusion")
  )) {
    result <- parse_facts(fact_answer(pk_fact(), bad), lines, "test")
    expect_equal(nrow(result$proposals), 0)
    expect_equal(nrow(result$facts), 2)
    expect_setequal(result$review$line, 1:2)
    expect_match(result$facts$reason[1], "batch")
    expect_equal(result$facts$model_offset[2], bad$plus_minus)
    expect_equal(result$facts$model_unit[2], bad$unit)
  }
  for (bad in list(
    pk_fact(3), pk_fact(time = Inf), pk_fact(unit = c("h", "hr")),
    pk_fact(offset = -2), pk_fact(event = "code"), c(pk_fact(), kind = "dose")
  )) {
    expect_error(parse_facts(fact_answer(bad), lines, "test"), "fact")
  }
  expect_error(
    parse_facts(fact_answer(pending = list(4)), lines, "test"), "unresolved"
  )
  expect_error(parse_facts(
    list(facts = rep(list(pk_fact()), 51), unresolved = list()),
    lines, "test"
  ), "fact")
  x <- parse_facts(fact_answer(pk_fact(), pending = list(1)), lines, "test")
  expect_equal(nrow(x$proposals), 0)
})

test_that("a disagreement exposes both the model and source deviation", {
  x <- parse_facts(
    fact_answer(pk_fact(1, 30, offset = 0, event = "iv_infusion")),
    document_lines("IV infusion over 30 minutes (+/- 5 min)"), "test"
  )
  expect_equal(nrow(x$proposals), 0L)
  expect_equal(x$facts$model_offset, 0)
  expect_equal(x$facts$plus_minus, 5)
  expect_match(x$review$reason, "disagrees")
})

test_that("mixed units, conditions and asymmetric windows stay on hold", {
  controls <- c(
    "PK draw 4 hours (\u00b160 minutes)", "PK draw 90 min \u00b1 2%",
    "If approved, repeat PK draw 90 min \u00b1 2 min",
    "PD and PK sample at 90 min \u00b1 2 min",
    "Predose PK draw at 90 min \u00b1 2 min",
    "PK draw 90 min \u00b1 2 min for cohort 2",
    "PK draw at 90 min \u00b1 2 min was removed",
    "IV infusion 30 minutes (-5/+10 minutes), 25 to 40 minutes.",
    "IV infusion approximately 30 minutes if no reaction.",
    "Interrupted IV infusion over 30 min \u00b1 5 min",
    "IV infusion over 30 min \u00b1 5 min, then maintenance dose",
    "PK draw at 90 min \u00b12 min. Next PK draw at 2 h \u00b11 h."
  )
  for (line in controls) {
    expect_equal(nrow(extract_study_facts(line)$proposals), 0, info = line)
  }
  x <- parse_facts(
    fact_answer(pk_fact(1, 4, "hours", 60)),
    document_lines(controls[1]), "test"
  )
  expect_equal(x$facts$offset_unit, "minutes")
  expect_match(x$review$reason, "unit")
  x <- extract_study_facts(
    "PK draw at 1 h (+/-0.5 h)\nPK draw at 60 min (+/-5 min)"
  )
  expect_equal(nrow(x$proposals), 0)
})

test_that("table headers support paired PK times", {
  d <- document_lines(
    c("PK draws post-dose", "2 and 6 minutes \u00b1 1 minute")
  )
  x <- parse_facts(
    fact_answer(pk_fact(2, 2, offset = 1), pk_fact(2, 6, offset = 1)),
    d, "test"
  )
  expect_equal(x$proposals$values, c("2;1;1", "6;1;1"))
  expect_equal(x$proposals$line, c(2, 2))
  y <- extract_study_facts("ECG\n2 and 6 minutes \u00b1 1 minute")
  expect_equal(nrow(y$proposals), 0)
})

test_that("an unsupported model reply never triggers the local parser", {
  p <- ai_custom("test", "http://127.0.0.1:1234/chat", documents = TRUE)
  reply <- mock_http(chat_fixture(NULL))
  expect_error(httr2::with_mocked_responses(
    function(req) reply, extract_study_facts("PK draw 1 h +/- 0.1 h", p, TRUE)
  ), "unsupported")
})

test_that("additional timing statements cannot mask conflicts", {
  for (d in c(
    "PK draw 4 h (+/-60 seconds)", "PK draw 1 h (+/-5)",
    "PK draw 4 h (+/-30 sec)", "PK draw 1 h +/- 2 mg",
    "PK draw 1 h +/- 2 days", "PK draw 1 h +/- 0.1 h or 2 h",
    "PK draw 1 h +/- 0.1 h. PK draw 1 h +/- 0.2 h.",
    "PK draw after infusion. IV infusion over 2 h (+/-0.25 h).",
    "PK samples\nDose given 1 h +/- 0.25 h before a meal.",
    "PK draw at 1 h +/- 0.25 h, 4 h +/- 60 minutes"
  )) {
    result <- extract_study_facts(d)
    expect_equal(nrow(result$proposals), 0, info = d)
  }
  d <- c(
    "IV infusion over 120 minutes (+/-10 min).",
    "The 120 minute infusion should be followed by an IV flush."
  )
  x <- extract_study_facts(d)
  expect_equal(x$proposals$values, "120")
  expect_equal(x$review$line, 2L)
  wrong <- parse_facts(
    fact_answer(pk_fact(1, 1, "h", 0.25)),
    document_lines("PK draw at 1 h +/-0.25 h, 4 h +/-60 min"), "test"
  )
  expect_equal(nrow(wrong$proposals), 0)
})

test_that("event references and headers have boundaries", {
  for (text in c(
    "Collect blood 30 min +/- 5 min before IV infusion.",
    "Check blood pressure 20 min +/- 2 min after IV infusion.",
    "Start IV infusion 1 h +/- 0.5 h after completion of baseline procedures.",
    "PK: the infusion ran over 1 h +/- 0.25 h.",
    "PK sample at 5 mg/ml with stability of 24 h +/- 1 h.",
    "PK sample definitions\nSafety assessments\n30 min +/- 5 min",
    "PK draw 2 h +/- 0.5 h\nAdditional PK assessment: 4 h +/- 60 minutes",
    "PK draw 90 minutes +/- 10 minutes and 2 hours +/- 2%",
    "PK draw at 90 minutes +/- 5 minutes or as clinically indicated.",
    "Infused at 1 h +/- 0.1 h after the IV line is placed.",
    "IV infusion 30 min +/- 5 min in arm A but not in arm B."
  )) {
    x <- extract_study_facts(text)
    expect_equal(nrow(x$proposals), 0, info = text)
  }
  iv <- extract_study_facts("IV infusion over 30 min +/- 5 min.")
  expect_equal(iv$proposals$kind, "duration")
  x <- extract_study_facts(
    "PK draw at 30 min +/- 5 min after end of IV infusion"
  )
  expect_equal(x$proposals$kind, "sample_window")
  expect_match(x$facts$reference, "end of IV infusion")
  x <- extract_study_facts("PK draw 24 hr (Day 15) +/- 4 hr")
  expect_equal(x$facts$reference, "Day 15")
})
