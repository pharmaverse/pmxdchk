# Offline regression assertions on the aggregate exports, not clinical truth labels.
source("dev/benchmark_external/inputs.R")
invisible(Sys.setlocale("LC_COLLATE", "C"))
counts <- function(name, old = FALSE) {
  dir <- if (old) "results" else "comparison"
  read.csv(file.path(root, dir, paste0(name, ".csv")), stringsAsFactors = FALSE)
}

testthat::test_that("comparison uses the intended snapshots without exporting source rows", {
  meta <- counts("environment")
  sha <- stats::setNames(meta$version, meta$component)
  testthat::expect_identical(sha[["reference"]], engine_revision)
  testthat::expect_identical(sha[["reference_sha256"]], engine_hash)
  testthat::expect_identical(sha[["candidate_sha256"]], fingerprint())
  paths <- list.files(file.path(root, "comparison"), full.names = TRUE)
  for (path in paths) {
    testthat::expect_true(endsWith(path, ".csv"))
    fields <- toupper(names(read.csv(path, nrows = 0L)))
    testthat::expect_false(any(fields %in% c(
      "ID", "USUBJID", "STUDYID", ".ROWID", "DATASET_ROW", "SOURCE_ROW",
      "SUBJECT", "DV", "TIME", "TAD", "YTYPE", "EVID", "DOB", "AGE", "WT"
    )))
  }
})

testthat::test_that("input completion is not confused with new rules or manual selection", {
  b <- counts("baseline")
  r <- counts("rules")
  old <- counts("rules", TRUE)
  check_keys <- c("study", "mode", "check_id")
  testthat::expect_equal(nrow(r), 2 * 6 * 41)
  testthat::expect_equal(anyDuplicated(r[check_keys]), 0L)
  testthat::expect_setequal(setdiff(r$check_id, old$check_id),
    c("CORE-TIME-005", "CORE-DOSE-008", "CORE-OBS-007")
  )
  for (i in seq_len(nrow(b))) {
    sel <- r$study == b$study[i] & r$mode == b$mode[i]
    for (status in c("pass", "flag", "error", "skip")) {
      testthat::expect_equal(sum(r$status[sel] == status), b[[status]][i])
    }
  }
  done <- r$status %in% c("pass", "flag") & r$mode == "as_read"
  testthat::expect_equal(sum(done & r$check_id %in% old$check_id), 116L)
  testthat::expect_equal(sum(done), 117L)
  mapped <- subset(b, mode == "pk_events")
  testthat::expect_equal(sum(mapped$rows), 8250L)
  testthat::expect_equal(sum(mapped$subjects), 211L)
  testthat::expect_equal(sum(mapped$subjects_linked), 25L)
  testthat::expect_equal(sum(mapped$flag), 9L)
  testthat::expect_equal(sum(mapped$pass), 122L)
  testthat::expect_equal(sum(mapped$skip), 115L)
  testthat::expect_equal(sum(b$error), 0L)
  u <- counts("review_inputs")
  testthat::expect_equal(sum(u$completed), 131L)
  testthat::expect_equal(sum(u$errors), 0L)
  testthat::expect_equal(u$kept_rows, mapped$rows)
  testthat::expect_equal(u$source_rows - u$kept_rows, 3989L * (u$study == "remifentanil"))
  testthat::expect_equal(u$selected_ytype[!is.na(u$selected_ytype)], 1)
  five <- u$study != "nimotuzumab"
  testthat::expect_equal(sum(u$high[five]), 2L)
  testthat::expect_equal(sum(u$additional[five]), 8L)
})

testthat::test_that("only the original combination outlier loses a common rule hit", {
  x <- counts("common_checks")
  testthat::expect_equal(nrow(x), 228L)
  testthat::expect_equal(anyDuplicated(x[c("study", "check_id")]), 0L)
  changed <- subset(x, before != after | before_n != after_n | lost + added > 0)
  testthat::expect_identical(changed$check_id, "CORE-OBS-005")
  testthat::expect_identical(changed$study, "ceftolozane")
  testthat::expect_equal(c(changed$lost, changed$added), c(1, 0))
  for (old in c(TRUE, FALSE)) {
    r <- subset(counts("rules", old), mode == "pk_events")
    idx <- match(paste(x$study, x$check_id), paste(r$study, r$check_id))
    testthat::expect_equal(if (old) x$before else x$after, r$status[idx])
    testthat::expect_equal(if (old) x$before_n else x$after_n, r$flagged[idx])
  }
  a <- counts("co_dose_reference")
  testthat::expect_equal(sum(a$observations), 2 * 191)
  testthat::expect_true(all(a$used_amt == a$source_amt))
  testthat::expect_equal(sum(a$amount_mismatch + a$elapsed_mismatch + a$first_mismatch), 0)
  testthat::expect_true(all(counts("analyte_mapping")$multi_analyte))
  split <- counts("split_drug")
  testthat::expect_equal(sum(split$pooled_only + split$split_only), 0)
  old <- counts("co_dose_attribution", TRUE)
  cov <- subset(counts("coverage"), study == "ceftolozane")
  testthat::expect_equal(cov$assessed, old$assessed[old$corrected == "both"])
  testthat::expect_equal(cov$small_group, 27L)
  testthat::expect_equal(counts("duplicates"), counts("duplicates", TRUE))
  testthat::expect_equal(counts("duplicates")$other, 22L)
  review <- counts("review_inputs")
  testthat::expect_equal(review$duplicate_priority[review$study == "ceftolozane"], "Medium")
})

testthat::test_that("the same perturbations and all negative controls are accounted for", {
  t <- counts("challenges")
  old <- counts("challenges", TRUE)
  shared <- c("study", "challenge", "target", "family", "eligible", "preflagged", "tested")
  testthat::expect_equal(t[shared], old[shared])
  testthat::expect_equal(sum(t$tested), 2845)
  testthat::expect_true(all(t$tested == t$hit + t$miss + t$error + t$skip))
  testthat::expect_equal(sum(t$error + t$skip + t$all_errors), 0)
  testthat::expect_true(all(t$hit[t$family != "dv_scale"] == old$hit[old$family != "dv_scale"]))
  testthat::expect_equal(sum(t$hit[t$family == "consistency"]), 2002)
  testthat::expect_equal(sum(t$hit[t$family == "dose_scale"]), 201)
  control <- counts("controls")
  testthat::expect_equal(nrow(control), 14L)
  testthat::expect_equal(sum(control$evaluated), 308)
  testthat::expect_equal(sum(control$errors + control$changed), 0L)
  testthat::expect_equal(counts("replication"), counts("replication", TRUE))
})

testthat::test_that("targeted probes separate TAD reconciliation from optional dose matching", {
  targeted <- counts("targeted_probes")
  timing <- counts("timing")
  testthat::expect_equal(targeted$observations, 321)
  testthat::expect_equal(targeted$tad_hits, 143)
  testthat::expect_equal(targeted$tad_hits, timing$gap_over_0_01h)
  testthat::expect_equal(targeted$tad_extra, 0)
  testthat::expect_equal(timing$checks_changed, 1)
  testthat::expect_equal(timing$gap_over_24h, 126)
  testthat::expect_equal(targeted$doses_compared, 120)
  testthat::expect_equal(targeted$unmodified_dose_flags, 0)
  testthat::expect_equal(targeted$distribution_hits, 3)
  testthat::expect_equal(targeted$reference_hits, targeted$injected)
  testthat::expect_equal(targeted$combined_hits, 12)
  testthat::expect_equal(counts("dv_scale"), counts("dv_scale", TRUE))
})

testthat::test_that("paired challenge counts reconcile with the full reference run", {
  x <- counts("paired_samples")
  testthat::expect_equal(nrow(x), 15L)
  testthat::expect_equal(anyDuplicated(x[c("study", "challenge")]), 0L)
  testthat::expect_false("nimotuzumab" %in% x$study)
  old <- subset(counts("sample_stress", TRUE), position == "all")
  j <- match(paste(x$study, x$challenge), paste(old$study, old$challenge))
  testthat::expect_identical(x$old_tested, old$tested[j])
  testthat::expect_identical(x$old_hits, old$hit[j])
  testthat::expect_true(all(x$paired_review <= x$paired_default))
  testthat::expect_true(all(x$new_high + x$new_medium == x$combined))
  testthat::expect_true(all(x$old_high + x$gained - x$lost == x$combined))
  testthat::expect_true(all(x$lost_small_group == x$lost))
  testthat::expect_true(all(x$combined <= x$new_assessed & x$new_assessed <= x$paired_review))
  testthat::expect_true(all(x$old_high <= x$old_assessed & x$old_assessed <= x$paired_review))
  for (challenge in unique(x$challenge)) {
    v <- x[x$challenge == challenge, ]
    testthat::expect_equal(sum(v$paired_default), 2801L)
    testthat::expect_equal(sum(v$paired_review), 2793L)
    testthat::expect_equal(sum(v$subjects), 199L)
  }
  totals <- function(name) {
    unname(as.vector(tapply(x[[name]], x$challenge, sum)[c("dv_x10", "dv_x100", "dv_x0.01")]))
  }
  testthat::expect_equal(totals("old_high"), c(634, 2409, 2413))
  testthat::expect_equal(totals("new_high"), c(635, 2400, 2407))
  testthat::expect_equal(totals("combined"), c(1930, 2744, 2749))
})

testthat::test_that("secondary cutoff comparisons use common targets, not repeated workloads", {
  keys <- c("study", "challenge")
  trade <- counts("review_tradeoffs")
  testthat::expect_equal(anyDuplicated(trade[keys]), 0L)
  x <- merge(counts("paired_samples"), trade, by = keys, all = TRUE)
  testthat::expect_equal(nrow(x), 15L)
  testthat::expect_equal(x$tested, x$paired_review)
  testthat::expect_true(all(x$extra_hits_4 <= x$new_medium))
  combined <- tapply(x$new_high + x$extra_hits_4, x$challenge, sum)
  testthat::expect_equal(
    as.numeric(combined[c("dv_x10", "dv_x100", "dv_x0.01")]), c(1236, 2662, 2656)
  )
  w <- unique(trade[setdiff(names(trade), c("challenge", "tested", "extra_hits_4"))])
  testthat::expect_equal(nrow(w), 5L)
  testthat::expect_equal(sum(w$baseline_subjects), 16)
  testthat::expect_equal(sum(w$extra_rows_4), 2)
  testthat::expect_equal(sum(w$extra_rows_3), 8)
  testthat::expect_equal(sum(w$extra_subjects_4), 1)
  testthat::expect_equal(sum(w$extra_subjects_3), 5)
  testthat::expect_equal(sum(w$newly_linked_4), 1)
  testthat::expect_equal(sum(w$newly_linked_3), 4)
})
