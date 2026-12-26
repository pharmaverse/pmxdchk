test_that("time after dose restarts at each dose record", {
  data <- data.frame(
    ID = c(1, 1, 1, 1, 2),
    TIME = c(-1, 0, 5, 24, 3),
    EVID = c(0, 1, 0, 1, 0), AMT = c(0, 10, 0, 5, 0)
  )
  expect_equal(since_dose(data)$time, c(NA, 0, 5, 0, NA))
})

test_that("plot_subject_profile returns NULL without observations", {
  sub <- add_review_columns(make_clean_nmpk())
  sub <- sub[sub$ID == 1, ]
  sub$flagged <- FALSE
  expect_s3_class(plot_subject_profile(sub, 1), "ggplot")
  expect_null(plot_subject_profile(sub[sub$EVID == 1, ], 1))
})

test_that("profiles do not join observations across clock resets", {
  data <- bench_crossover(4)
  sub <- add_review_columns(data[data$ID == 1, ])
  sub$flagged <- FALSE
  plots <- list(
    plot_subject_profile(sub, 1),
    plot_finding_profiles(data, "1"),
    plot_population_profile(sub)
  )
  for (p in plots) {
    layer <- which(vapply(p$layers, function(x) {
      inherits(x$geom, "GeomLine")
    }, logical(1)))
    expect_length(unique(ggplot2::ggplot_build(p)$data[[layer]]$group), 2L)
  }
})

test_that("fractional intervals include the dose at the boundary", {
  data <- data.frame(
    ID = 1, TIME = c(0, 0.3, 0.4), EVID = c(1, 0, 0),
    AMT = c(10, 0, 0), ADDL = c(3, 0, 0), II = c(0.1, 0, 0)
  )
  expect_equal(since_dose(data)$time, c(0, 0, 0.1))
})

test_that("plot_subject_profile draws a flagged dose record in red", {
  sub <- add_review_columns(make_clean_nmpk())
  sub <- sub[sub$ID == 1, ]
  sub$flagged <- sub$EVID == 1
  plot <- plot_subject_profile(sub, 1)
  red_dose <- vapply(plot$layers, function(layer) {
    inherits(layer$geom, "GeomVline") && nrow(layer$data) > 0 &&
      identical(layer$aes_params$colour, "#dc2626")
  }, logical(1))
  expect_equal(sum(red_dose), 1)
})

test_that("plot_population_profile handles each time axis and colouring", {
  data <- make_multidose_nmpk()
  expect_s3_class(plot_population_profile(data), "ggplot")
  expect_s3_class(
    plot_population_profile(data, time_axis = "last", color_by = "dose"),
    "ggplot"
  )
  expect_s3_class(plot_population_profile(data, color_by = "SEX"), "ggplot")
  expect_null(plot_population_profile(data[data$EVID == 1, ]))
})

test_that("the overview and checks use the same time after implied doses", {
  data <- bench_addl()
  data <- data[data$ID == 1, ]
  p <- plot_population_profile(data, time_axis = "last")
  elapsed <- since_dose(data)$time[data$EVID == 0]
  expect_equal(p$data$time, sort(elapsed))
  expect_equal(max(p$data$time), 24)
})

test_that("findings_list shows the triage state of findings to review", {
  data <- make_clean_nmpk()
  data$AMT[1] <- 0
  findings <- run_nmpk_checks(data)
  rows <- findings_list(findings, c("CORE-DOSE-001" = "reject"))
  flagged <- findings$check_id == "CORE-DOSE-001"
  expect_equal(rows$triage[flagged], "not an issue")
  expect_equal(rows$result[flagged], "1 record")
  expect_true(all(rows$triage[findings$status == "pass"] == ""))
})

test_that("flagged_label names what was counted", {
  expect_equal(flagged_label(1, "record"), "1 record")
  expect_equal(flagged_label(c(0, 2), "subject"), c("0 subjects", "2 subjects"))
})

test_that("unchanged_findings lists the findings a re-run left as they were", {
  data <- make_clean_nmpk()
  data$AMT[1] <- 0
  first <- run_nmpk_checks(data, thresholds = list(min_quantifiable_n = 4))
  second <- run_nmpk_checks(data, thresholds = list(min_quantifiable_n = 5))
  flagged <- first$check_id[first$status == "flag"]
  expect_setequal(flagged, c("CORE-DOSE-001", "CORE-OBS-006"))
  expect_equal(unchanged_findings(first, second), "CORE-DOSE-001")
  expect_setequal(unchanged_findings(first, first), flagged)
  expect_equal(unchanged_findings(NULL, first), character())
})

test_that("a different set of affected records invalidates a decision", {
  data <- make_clean_nmpk()
  data$AMT[1] <- 0
  first <- run_nmpk_checks(data)
  data$AMT[c(1, 5)] <- c(100, 0)
  second <- run_nmpk_checks(data)
  expect_false("CORE-DOSE-001" %in% unchanged_findings(first, second))
})

test_that("changed study comparisons invalidate an otherwise identical flag", {
  data <- bench_pooled()
  study_b <- data$STUDYID == "STUDY-B"
  data$DV[study_b] <- data$DV[study_b] * 100
  data <- data[!(data$TIME == 2 & data$ID %in% 1:10), ]
  first <- run_nmpk_checks(data)
  second <- run_nmpk_checks(data, thresholds = list(outlier_min_n = 6))
  id <- "CORE-INT-003"
  a <- attr(first, "results")[[id]]
  b <- attr(second, "results")[[id]]
  expect_equal(a$status, "flag")
  expect_identical(a$message, b$message)
  expect_true(2 %in% a$summary_table$time)
  expect_false(2 %in% b$summary_table$time)
  expect_false(id %in% unchanged_findings(first, second))
})

test_that("empty review exports retain their CSV headers", {
  data <- make_clean_nmpk()
  f <- run_nmpk_checks(data)
  expect_no_warning(subjects <- export_subject_decisions(f))
  expect_equal(nrow(subjects), 0L)
  expect_named(subjects, c(
    "check_id", "title", "severity", "ID", "triage_state", "decided_for",
    "triage_comment"
  ))
  expect_named(
    export_flagged_records(f), c("check_id", "dataset_row", names(data))
  )
  expect_named(export_finding_tables(f), c("check_id", "table"))
})

test_that("export_flagged_records returns rows of the uploaded dataset", {
  raw <- make_clean_nmpk()
  names(raw)[names(raw) == "TIME"] <- "AFRLT"
  raw$DV[1] <- 5 # a DV value on a dose record
  raw$AMT[5] <- 0
  findings <- run_nmpk_checks(raw, mapping = c(TIME = "AFRLT"))
  out <- export_flagged_records(findings)
  expect_named(out, c("check_id", "dataset_row", "issue", names(raw)))
  expect_equal(
    out$dataset_row[out$check_id == "CORE-DOSE-001"], "5"
  )
  expect_equal(
    out$issue[out$check_id == "CORE-OBS-001"], "dose record with a DV value"
  )
  clean <- run_nmpk_checks(make_clean_nmpk())
  expect_equal(nrow(export_flagged_records(clean)), 0)
})

test_that("export_finding_tables covers subject-level findings", {
  data <- make_multidose_nmpk()
  data <- data[!(data$ID == 2 & data$EVID == 1), ]
  data$AGE[data$ID == 4] <- 900
  findings <- run_nmpk_checks(data)
  out <- export_finding_tables(findings)
  expect_true(all(c("check_id", "table", "ID") %in% names(out)))
  expect_equal(
    out$ID[out$check_id == "CORE-DOSE-003" & out$table == "subjects"], "2"
  )
  expect_true("CORE-COV-005" %in% out$check_id[out$table == "summary"])
  expect_false("CORE-STRUCT-004" %in% out$check_id) # passed: not exported
})

test_that("export_run_info records how the findings were produced", {
  raw <- make_clean_nmpk()
  names(raw)[names(raw) == "ID"] <- "USUBJIDN"
  findings <- run_nmpk_checks(
    raw,
    mapping = c(ID = "USUBJIDN"), dataset = "study1.csv"
  )
  info <- export_run_info(findings)
  value <- stats::setNames(info$value, info$item)
  expect_equal(value[["dataset"]], "study1.csv")
  expect_equal(value[["study type"]], "All, Single Dose")
  expect_equal(value[["threshold: outlier_nmad"]], "5")
  expect_equal(value[["mapping: ID"]], "USUBJIDN")
  expect_true("covariates: continuous" %in% info$item)
  checks <- findings$status[findings$kind == "check"]
  completed <- sum(checks %in% c("pass", "flag"))
  expect_equal(value[["checks run"]], as.character(completed))
  expect_equal(value[["checks skipped"]], as.character(sum(checks == "skip")))
  expect_equal(value[["checks failed"]], "0")
  expect_true("pmxdchk version" %in% info$item)
})

test_that("finding_has_profile is limited to record or PK subject findings", {
  data <- make_multidose_nmpk()
  data$AMT[data$ID == 1 & data$EVID == 1] <- 0
  data$AGE[data$ID == 2] <- 900
  results <- attr(run_nmpk_checks(data), "results")
  expect_true(finding_has_profile(results[["CORE-DOSE-001"]]))
  expect_false(finding_has_profile(results[["CORE-COV-005"]]))
  expect_false(finding_has_profile(results[["CORE-STRUCT-001"]]))
})

test_that("signif_doubles leaves dates, integers, and text untouched", {
  data <- data.frame(
    x = 1.23456789, n = 2L, when = as.POSIXct("2026-01-01 10:00", tz = "UTC"),
    day = as.Date("2026-01-01"), label = "a"
  )
  out <- signif_doubles(data, 3)
  expect_equal(out$x, 1.23)
  expect_identical(out[-1], data[-1])
})

test_that("read_nmpk_file guesses the delimiter and reads '.' as missing", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  for (sep in c(",", ";", "\t")) {
    writeLines(c(
      paste(c("ID", "TIME", "DV"), collapse = sep),
      paste(c("1", "0", "."), collapse = sep),
      paste(c("1", "1", "5.5"), collapse = sep)
    ), path)
    data <- read_nmpk_file(path)
    expect_named(data, c("ID", "TIME", "DV"))
    expect_equal(data$DV, c(NA, 5.5))
  }
})

test_that("read_nmpk_file keeps a rare text value instead of dropping it", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  data <- data.frame(ID = as.character(rep(1:300, each = 10)), DV = 1.5)
  data$ID[2900] <- "X12"
  utils::write.csv(data, path, row.names = FALSE, quote = FALSE)
  read <- read_nmpk_file(path)
  expect_equal(read$ID[2900], "X12")
  expect_type(read$DV, "double")
  expect_equal(attr(read, "n_problems"), 0L)
})

test_that("read_nmpk_file counts rows with the wrong number of fields", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c("ID,TIME,DV", "1,0,5", "1,1", "1,2,4,9"), path)
  expect_equal(attr(read_nmpk_file(path), "n_problems"), 2L)
})

test_that("export_flagged_records keeps the values as they were uploaded", {
  raw <- make_clean_nmpk()
  raw$DV <- as.character(raw$DV)
  raw$DV[2] <- "BLQ" # an observation with MDV = 0
  findings <- run_nmpk_checks(raw)
  out <- export_flagged_records(findings)
  expect_equal(out$DV[out$check_id == "CORE-OBS-001"], "BLQ")
})

test_that("export_subject_decisions resolves the decision for each subject", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1 & data$ID %in% 1:3] <- 0 # CORE-DOSE-001, 3 subjects
  findings <- run_nmpk_checks(data)
  triage <- data.frame(
    check_id = "CORE-DOSE-001", triage_state = "accept",
    triage_comment = "ask the programmer"
  )
  own <- data.frame(
    check_id = "CORE-DOSE-001", ID = "2", triage_state = "reject"
  )

  out <- export_subject_decisions(findings, triage, own)
  dose <- out[out$check_id == "CORE-DOSE-001", ]
  expect_equal(dose$ID, c("1", "2", "3"))
  expect_equal(dose$triage_state, c("accept", "reject", "accept"))
  expect_equal(dose$decided_for, c("finding", "subject", "finding"))
  expect_equal(unique(dose$triage_comment), "ask the programmer")

  none <- export_subject_decisions(findings)
  expect_true(all(none$triage_state == "untriaged"))
  expect_true(all(none$decided_for == "finding"))
})

test_that("a subject decision lasts while the check still flags the subject", {
  data <- make_multidose_nmpk()
  data$AMT[data$EVID == 1 & data$ID %in% 1:2] <- 0
  first <- run_nmpk_checks(data)
  own <- data.frame(
    check_id = "CORE-DOSE-001", ID = c("1", "2"),
    triage_state = c("accept", "reject")
  )
  expect_equal(current_subject_decisions(own, first), own)

  data$AMT[data$EVID == 1 & data$ID == 2] <- 100 # subject 2 is corrected
  second <- run_nmpk_checks(data)
  expect_equal(current_subject_decisions(own, second)$ID, "1")
  expect_equal(nrow(current_subject_decisions(own, NULL)), 0)
})

test_that("guess_mapping reads a header marked for NONMEM to ignore", {
  mapping <- guess_mapping(c("#ID", "TIME", "DV"))
  expect_equal(mapping[["ID"]], "#ID")
})

test_that("read_nmpk_file reports the column names it had to change", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c("ID,DV,DV", "1,2,3"), path)
  expect_equal(attr(read_nmpk_file(path), "renamed"), c("DV...2", "DV...3"))
  writeLines(c("ID,TIME,DV", "1,0,5"), path)
  expect_length(attr(read_nmpk_file(path), "renamed"), 0)
})

test_that("follow_guess keeps what the user added and removed", {
  expect_equal(
    follow_guess(
      guess = c("AGE", "WT", "HTBL"), shown = c("AGE", "WT"),
      now = c("AGE", "ALB")
    ),
    c("AGE", "HTBL", "ALB")
  )
  expect_equal(follow_guess("AGE", shown = "AGE", now = NULL), character())
})

test_that("pick_subject keeps the subject shown unless another is asked for", {
  ids <- c("1", "2", "3")
  expect_equal(pick_subject(ids, wanted = "3", current = "2"), "3")
  expect_equal(pick_subject(ids, wanted = NULL, current = "2"), "2")
  expect_equal(pick_subject(ids, wanted = "9", current = "2"), "2")
  expect_equal(pick_subject(ids, wanted = NULL, current = "9"), "1")
  expect_null(pick_subject(character(), wanted = NULL, current = "2"))
})

test_that("findings_list shows no severity for a summary", {
  findings <- run_nmpk_checks(make_clean_nmpk())
  rows <- findings_list(findings, character())
  expect_true(all(rows$severity[findings$kind == "summary"] == ""))
  expect_true(all(rows$severity[findings$kind == "check"] != ""))
})
