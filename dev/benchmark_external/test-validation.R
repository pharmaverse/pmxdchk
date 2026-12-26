# Rscript --vanilla dev/benchmark_external/test-validation.R
# Offline checks of the scoring code and frozen aggregate exports.
source("dev/benchmark_external/inputs.R")
source(file.path(root, "challenges.R"))
source(file.path(root, "coverage.R"))
source(file.path(root, "probes.R"))
load_engine()
read_result <- function(name) {
  read.csv(file.path(root, "results", paste0(name, ".csv")), stringsAsFactors = FALSE)
}

testthat::test_that("only the expected evidence is credited", {
  flag <- list(status = "flag", flagged_records = data.frame(
    .rowid = c(4L, 5L), duplicate_type = "exact duplicate row"
  ), subjects = "other")
  testthat::expect_false(on_target(flag, "invalid_evid", 6, 1))
  testthat::expect_false(on_target(flag, "remove_obs", 4, 1))
  testthat::expect_true(on_target(flag, "duplicate", 4, 1, list()))
  testthat::expect_false(on_target(flag, "duplicate", 5, 1, list()))
  flag$flagged_records$duplicate_type[1] <- "same key, different values"
  testthat::expect_false(on_target(flag, "duplicate", 4, 1, list()))
  flag$summary_table <- data.frame(variable = "TIME", n_unparsable = 1)
  testthat::expect_false(on_target(flag, "text_time", 1, 1, flag))
  testthat::expect_true(on_target(flag, "text_time", 1, 1, list()))
  for (status in c("pass", "error", "skip")) {
    flag$status <- status
    testthat::expect_false(on_target(flag, "invalid_evid", 4, 1))
  }
})

testthat::test_that("a pre-existing alert is excluded, even when the rule flags elsewhere", {
  x <- data.frame(
    ID = c(1, 1, 2, 2), TIME = c(0, 1, 0, 1), EVID = c(1, 0, 1, 0),
    AMT = c(10, 0, 10, 0), MDV = c(1, 0, 1, 0), DV = c(NA, NA, NA, 2)
  )
  f <- pmxdchk::run_nmpk_checks(x)
  scenario <- cases[cases$challenge == "missing_dv", ]
  testthat::expect_identical(score_one(x, f, scenario, 2)$outcome, "preflagged")
  testthat::expect_identical(score_one(x, f, scenario, 4)$outcome, "hit")
  testthat::expect_equal(x$DV[4], 2)
})

testthat::test_that("the reference schedule distinguishes paired drugs across repeats", {
  x <- data.frame(
    ID = 1, TIME = rep(c(0, 2, 10), each = 2), EVID = c(1, 1, 0, 0, 0, 0),
    AMT = c(20, 10, 0, 0, 0, 0), CMT = c(1, 3),
    II = c(8, 8, 0, 0, 0, 0), ADDL = c(1, 1, 0, 0, 0, 0)
  )
  r <- drug_reference(x)
  testthat::expect_identical(r, drug_reference(reverse_co_doses(x)))
  testthat::expect_equal(r$amt, c(20, 10, 20, 10))
  testthat::expect_equal(r$elapsed, rep(2, 4))
  testthat::expect_identical(r$first, c(TRUE, TRUE, FALSE, FALSE))
})

testthat::test_that("eligibility is a record count, not a distinct-subject count", {
  x <- data.frame(
    ID = c(1, 1, 1, 2, 2), TIME = 1, EVID = 0, MDV = 0, DV = 1:5
  )
  timing <- list(time = rep(1, 5), first = rep(TRUE, 5), amount = rep(1, 5))
  g <- comparison_groups(x, timing)
  testthat::expect_true(all(g$assessed))
  testthat::expect_true(all(g$distinct == 2))
  timing$time[1] <- 4
  testthat::expect_false(any(comparison_groups(x, timing)$assessed))
})

testthat::test_that("baseline, controls and rule-level exports reconcile", {
  b <- read_result("baseline")
  rules <- read_result("rules")
  testthat::expect_equal(nrow(b), 2L * nrow(sources))
  testthat::expect_equal(nrow(rules), nrow(b) * 38L)
  testthat::expect_false(anyDuplicated(rules[c("study", "mode", "check_id")]) > 0)
  for (i in seq_len(nrow(b))) {
    sel <- rules$study == b$study[i] & rules$mode == b$mode[i]
    for (status in c("pass", "flag", "error", "skip")) {
      testthat::expect_equal(sum(rules$status[sel] == status), b[[status]][i])
    }
  }
  pk <- b[b$mode == "pk_events", ]
  testthat::expect_equal(sum(pk$rows), 8250)
  testthat::expect_equal(sum(pk$subjects), 211)
  testthat::expect_equal(sum(pk$subjects_linked), 18)
  testthat::expect_equal(sum(pk$unlinked_flags), 0)
  testthat::expect_equal(sum(b$error), 0)
  testthat::expect_equal(sum(pk$flag), 9)
  testthat::expect_equal(sum(pk$skip), 98)
  ctrl <- read_result("controls")
  testthat::expect_equal(sum(ctrl$changed + ctrl$errors), 0)
  testthat::expect_equal(sum(ctrl$evaluated), 306)
})

testthat::test_that("targeted and all-sample results agree at the same positions", {
  t <- read_result("challenges")
  testthat::expect_true(all(t$eligible == t$tested + t$preflagged))
  testthat::expect_true(all(t$tested == t$hit + t$miss + t$error + t$skip))
  testthat::expect_equal(sum(t$tested), 2845)
  testthat::expect_equal(sum(t$all_errors), 0)
  testthat::expect_equal(sum(t$hit[t$family == "consistency"]), 2002)
  s <- read_result("sample_stress")
  testthat::expect_true(all(s$tested == s$hit + s$missed_assessed + s$too_few))
  testthat::expect_true(all(s$tested == s$positive - s$preflagged))
  first <- s[s$position == "first", ]
  match_cols <- c("study", "challenge", "tested", "hit", "preflagged")
  full <- t[t$family == "dv_scale", match_cols]
  testthat::expect_equal(nrow(full), 18L)
  testthat::expect_equal(nrow(first), nrow(full))
  testthat::expect_equal(nrow(merge(full, first, by = match_cols)), nrow(full))
  all_dv <- s[s$position == "all" & s$study != "nimotuzumab", ]
  testthat::expect_equal(
    as.numeric(tapply(all_dv$tested, all_dv$challenge, sum)),
    rep(2801, 3)
  )
  testthat::expect_equal(
    as.numeric(tapply(all_dv$hit, all_dv$challenge, sum)),
    c(2421, 635, 2413)
  )
  th <- read_result("thresholds")
  testthat::expect_equal(nrow(th), 45L)
  testthat::expect_true(all(th$common_hit <= th$common_assessed))
  testthat::expect_true(all(th$common_assessed <= th$common_tested))
  testthat::expect_equal(sum(th$common_tested[th$cutoff == 3]), 3 * 2793)
  testthat::expect_equal(sum(th$baseline_flags[th$cutoff == 5]), 3 * 3)
})

testthat::test_that("the natural signals are traceable without subject identifiers", {
  d <- read_result("duplicates")
  testthat::expect_equal(d$keys_only_num_differs, 11)
  testthat::expect_equal(d$obs + d$doses + d$exact_rows, 0)
  z <- read_result("co_dose_reference")
  testthat::expect_equal(z$amount_mismatch, c(101, 0, 0, 90))
  testthat::expect_equal(sum(z$elapsed_mismatch), 0)
  a <- read_result("co_dose_attribution")
  testthat::expect_equal(a$original_flag_group_n, c(5, 5, 4, 4))
  testthat::expect_equal(a$original_flag_assessed, c(TRUE, TRUE, FALSE, FALSE))
  t <- read_result("timing")
  testthat::expect_equal(t$gap_over_0_01h, 143)
  testthat::expect_equal(t$gap_over_24h, 126)
  testthat::expect_equal(t$internal_timing_mismatches + t$checks_changed, 0)
  levels <- read_result("dose_levels")
  testthat::expect_equal(sum(levels$baseline_agreement), 120)
  testthat::expect_equal(sum(levels$detected), 3)
  testthat::expect_equal(sum(levels$would_differ_from_dos), 12)
  labels <- read_result("analyte_mapping")
  testthat::expect_equal(labels$reference_mismatches, c(101, 101))
  testthat::expect_equal(labels$multi_analyte, c(FALSE, TRUE))
  replications <- read_result("replication")
  testthat::expect_equal(sum(replications$dv_matched), 2112)
  testthat::expect_equal(sum(replications$dose_match, na.rm = TRUE), 65)
  files <- list.files(file.path(root, "results"), pattern = "[.]csv$", full.names = TRUE)
  for (file in files) {
    fields <- names(read.csv(file, nrows = 0))
    testthat::expect_false(any(fields %in% c("ID", "USUBJID", "DV", "TIME", ".rowid")))
  }
})

testthat::test_that("the published study and threshold tables match the frozen counts", {
  text <- readLines("docs/external_validation.md", warn = FALSE, encoding = "UTF-8")
  table_rows <- text[startsWith(text, "| ")]
  number <- function(x) formatC(x, format = "d", big.mark = ",")
  cells <- function(...) paste0("| ", paste(c(...), collapse = " | "), " |")
  b <- read_result("baseline")
  trial <- read_result("sample_stress")
  challenge <- c("dv_x10", "dv_x100", "dv_x0.01")
  linear <- trial[trial$study != "nimotuzumab", ]
  for (i in seq_len(nrow(sources))) {
    s <- sources[i, ]
    name <- if (s$study == "ceftolozane") "Ceftolozane + tazobactam" else tools::toTitleCase(s$study)
    rows <- b[b$study == s$study, ]
    pk <- rows[rows$mode == "pk_events", ]
    expected <- cells(
      name, s$subjects, number(s$observations), rows$pass + rows$flag,
      pk$flag, pk$skip, pk$subjects_linked
    )
    testthat::expect_true(expected %in% table_rows, info = expected)
    if (s$study == "nimotuzumab") next
    d <- linear[linear$study == s$study & linear$position == "all", ]
    expected <- cells(name, number(d$tested[1]), number(d$hit[match(challenge, d$challenge)]))
    testthat::expect_true(expected %in% table_rows, info = expected)
  }
  thresholds <- read_result("thresholds")
  for (k in 5:3) {
    d <- thresholds[thresholds$cutoff == k, ]
    n <- sum(d$common_tested[d$challenge == "dv_x10"])
    alerts <- sum(d$baseline_flags[d$challenge == "dv_x10"])
    hits <- tapply(d$common_hit, d$challenge, sum)[challenge]
    label <- if (k == 5) "5 MAD, default" else paste(k, "MAD")
    expected <- cells(label, alerts, sprintf("%s (%.1f%%)", number(hits), hits * 100 / n))
    testthat::expect_true(expected %in% table_rows, info = expected)
  }
})
