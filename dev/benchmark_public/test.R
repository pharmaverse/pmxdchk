# Offline assertions for the scorer and pinned corpus; no LLM requests.
source("dev/benchmark_public/score.R")
source(file.path(bench, "spec.R"))
source(file.path(bench, "guard.R"))
source(file.path(bench, "score_timing.R"))
source(file.path(bench, "execution.R"))
source(file.path(bench, "timing_screen.R"))
root <- Sys.getenv("PMXD_BENCH_DIR")
directory <- file.path(root, "sources")

testthat::test_that("the study split is disjoint and labels are not inputs", {
  held <- grepl("^[HX]", cases$case)
  testthat::expect_length(intersect(cases$id[held], cases$id[!held]), 0)
  testthat::expect_length(unique(cases$id[held]), 10)
  testthat::expect_true(all(cases$id %in% sources$id))
  testthat::expect_false(anyDuplicated(read_table("text_hashes.csv")$sha256) > 0)
  testthat::expect_equal(nrow(read_table("page_hashes.csv")), 11)
  testthat::expect_equal(nrow(read_table("retrieval_hashes.csv")), 75)
})

testthat::test_that("scope, unit, tolerance, and one-to-one matches are strict", {
  a <- targets[1, ]
  testthat::expect_true(same_rule(a, transform(a, values = "60.0")))
  testthat::expect_false(same_rule(a, transform(a, unit = "g")))
  testthat::expect_false(same_rule(a, transform(a, where = "ARM=A")))
  testthat::expect_false(same_rule(a, transform(a, tolerance = 1)))
  testthat::expect_false(same_rule(a, transform(a, group = "ID")))
  testthat::expect_identical(match_targets(rbind(a, a), a), c(1L, NA_integer_))
  testthat::expect_identical(match_targets(a, rbind(a, a)), 1L)
  testthat::expect_identical(match_targets(a, NULL), NA_integer_)
})

testthat::test_that("timing targets require the right line and the allowed deviation", {
  s <- read_table("timing_sources.csv")
  testthat::expect_length(intersect(s$id, sources$id), 0)
  testthat::expect_equal(length(unique(s$id)), 14)
  later <- read_table("transfer_sources.csv")
  testthat::expect_length(intersect(later$id, c(sources$id, s$id)), 0)
  testthat::expect_equal(length(unique(later$id)), 14)
  testthat::expect_equal(
    c(read_table("timing_hashes.csv")$case, read_table("transfer_hashes.csv")$case),
    timing_cases$case
  )
  testthat::expect_true(all(timing_cases$id %in% c(s$id, later$id)))
  t <- timing_targets(timing_cases[1, ])
  p <- transform(t, quote = c("PK 90 minutes (+/- 2)", "PK 120 minutes (+/- 5)"))
  testthat::expect_identical(time_hits(t, p, TRUE), 1:2)
  p$line[1] <- 1372
  testthat::expect_identical(time_hits(t, p), c(NA_integer_, 2L))
  p$line <- t$line
  p$quote[1] <- "PK draw in K2 at 90 minutes"
  testthat::expect_identical(time_hits(t, p, TRUE), c(NA_integer_, 2L))
  t <- timing_targets(timing_cases[timing_cases$case == "T06", ])
  testthat::expect_identical(time_hits(t, transform(t, tolerance = 0)), NA_integer_)
})

testthat::test_that("fact candidates keep source IDs through package confirmation", {
  testthat::skip_if(!nzchar(root), "Set PMXD_BENCH_DIR for the local package checks.")
  doc <- data.frame(
    line = 223L, location = "Page 3", text = "PK sample at 37 minutes (\u00b13 minutes).",
    row.names = "223"
  )
  z <- list(event = "pk_draw", time = 37, plus_minus = 3, unit = "minutes", line = 223)
  draft <- function(f) fact_rules(list(facts = list(f), unresolved = list()), doc)
  p <- draft(z)
  testthat::expect_equal(p$line, 223)
  testthat::expect_equal(p$values, "37;3;3")
  testthat::expect_equal(p$tolerance, 0)
  testthat::expect_silent(pmxdchk.ai::confirm_study_rules(p, 1, "test fixture", doc))
  testthat::expect_error(draft(modifyList(z, list(plus_minus = 4))))
  testthat::expect_error(draft(modifyList(z, list(line = 224))))
  testthat::expect_error(draft(modifyList(z, list(unit = "hours"))))
  doc$text <- "Plasma PK: 37 minutes (\u00b13 minutes) postinfusion of study drug"
  testthat::expect_equal(lexical_time(doc)$kind, "sample_window")
  testthat::expect_equal(lexical_time(doc)$values, "37;3;3")
  doc$text <- "PK: 37 hours (\u00b13 minutes)"
  testthat::expect_null(lexical_time(doc))
  doc$text <- "IV infusion over 37 minutes (\u00b13 minutes)"
  testthat::expect_equal(lexical_time(doc)$kind, "duration")
  testthat::expect_equal(lexical_time(doc)$tolerance, 3)
})

testthat::test_that("rejection and silence are not explicit abstentions", {
  x <- cases[cases$case == "N01", ]
  score <- function(p, text) {
    run <- list(proposal = p, detail = list(text = text), seconds = 0)
    score_one(x, data.frame(), run, "test")$row$status
  }
  testthat::expect_identical(score(NULL, ""), "rejected")
  p <- structure(data.frame(), unresolved = 523L)
  testthat::expect_identical(score(p, '{"unresolved":[]}'), "empty")
  testthat::expect_identical(score(p, '{"unresolved":[523]}'), "explicit_hold")
})

testthat::test_that("a matching numeric substring cannot authorize an open range", {
  row <- targets[targets$case == "P09", ]
  row$quote <- "BMI >18 and <32 kg/m2."
  testthat::expect_identical(source_screen(row), "bounds")
  row$quote <- "BMI 18 to 32 kg/m2 inclusive."
  testthat::expect_identical(source_screen(row), "candidate")
  row$values <- "18;99"
  testthat::expect_identical(source_screen(row), "number")
})

testthat::test_that("the benchmark snapshot reconciles without live requests", {
  results <- Sys.getenv("PMXD_OUTPUT", file.path(bench, "results"))
  load <- function(name) read.csv(file.path(results, paste0(name, ".csv")))
  d <- load("document_cases")
  p <- load("proposals")
  testthat::expect_equal(nrow(d), 496)
  testthat::expect_equal(sum(d$proposals), nrow(p))
  testthat::expect_equal(sum(d$matched), sum(p$matched))
  testthat::expect_true(all(d$matched <= d$expected))
  testthat::expect_true(all(d$proposals == d$matched + d$extra))
  testthat::expect_true(all(d$valid == (d$status != "rejected")))
  testthat::expect_true(all(d$proposals[!d$valid] == 0))
  testthat::expect_false(any(d$explicit[!d$valid]))
  testthat::expect_equal(d$explicit, d$status == "explicit_hold")
  testthat::expect_equal(sum(load("panels")$matched), sum(d$matched))
  testthat::expect_equal(sum(load("panels")$cases), nrow(d))
  testthat::expect_equal(nrow(load("retrieval")), 150)
  source(file.path(bench, "lexical.R"), local = TRUE)
  baseline <- load("lexical")
  routing <- fallback(baseline, load("retrieval"))
  testthat::expect_equal(routing, load("routing"))
  testthat::expect_equal(routing$requests, c(0, 75, 50, 75, 50))
  testthat::expect_true(all(routing$matched <= 12))
  testthat::expect_equal(
    sum(load("retrieval")$proposals),
    nrow(load("retrieved_proposals"))
  )
  testthat::expect_equal(sum(load("dictionary_targets")$matched), 28)
  testthat::expect_true(all(load("execution")$correct))
  timed <- load("timing_cases")
  panels <- load("timing_panels")
  testthat::expect_equal(nrow(timed), 238)
  testthat::expect_equal(nrow(panels), 10)
  testthat::expect_true(all(panels$expected == 15 & panels$review_cases == 15))
  testthat::expect_equal(sum(panels$overreach), sum(timed$status == "overreach"))
  replay <- load("timing_replay")
  testthat::expect_equal(nrow(replay), 94)
  f <- timed[startsWith(timed$mode, "pk_facts") | startsWith(timed$mode, "transfer"), ]
  testthat::expect_equal(replay$case, f$case)
  testthat::expect_equal(replay$mode, f$mode)
  testthat::expect_equal(replay$strict, f$supported)
  testthat::expect_equal(replay$strict_n, f$proposals)
  routes <- load("timing_routes")
  testthat::expect_equal(nrow(routes), 14)
  testthat::expect_true(all(routes$proposed == routes$matched + routes$extras))
  testthat::expect_true(all(routes$overreach <= routes$review_cases))
  testthat::expect_equal(sum(routes$matched[routes$method == "screened"]), sum(replay$screened))
  testthat::expect_equal(sum(timed$supported), sum(panels$supported))
  testthat::expect_equal(sum(timed$proposals), nrow(load("timing_proposals")))
  testthat::expect_equal(sum(timed$supported), sum(load("timing_proposals")$matched))
  testthat::expect_true(all(timed$supported <= timed$line_match))
  testthat::expect_true(all(timed$line_match <= timed$matched))
  testthat::expect_true(all(timed$explicit == (timed$status == "explicit_hold")))
  testthat::expect_equal(nrow(load("timing_execution")), sum(timed$expected[timed$complete]))
  testthat::expect_true(all(load("timing_execution")$correct))
  b <- load("timing_boundaries")
  testthat::expect_equal(nrow(b), 30)
  testthat::expect_true(all(b$early == "flag" & b$late == "flag"))
  testthat::expect_true(all(b$at_lower == "pass" & b$at_upper == "pass"))
  testthat::expect_true(all(b$no_unit == "review"))
  testthat::expect_true(all(load("reviews")$marker_absent))
  testthat::expect_true(all(load("reviews")$expected_target))
  testthat::expect_true(all(load("controls")$quiet))
  requests <- load("requests")
  testthat::expect_false(anyDuplicated(requests[c("mode", "panel", "id")]) > 0)
  testthat::expect_equal(nrow(requests), 1010L)
  testthat::expect_equal(sum(requests$panel == "synthetic"), 104L)
  testthat::expect_equal(sum(requests$panel == "transfer"), 46L)
  testthat::expect_true(all(nchar(requests$response_sha256) %in% c(0L, 64L)))
  testthat::expect_equal(
    nrow(requests) + nrow(load("evidence_scopes")) + nrow(load("reason_contrasts")),
    1052L
  )
  x <- load("reason_contrasts")
  pairs <- split(x, list(x$model, x$check_id, x$include), drop = TRUE)
  testthat::expect_length(pairs, 12)
  testthat::expect_true(all(vapply(pairs, function(z) {
    length(unique(z$evidence_hash)) == if (z$include[1]) 2 else 1
  }, logical(1))))
})

testthat::test_that("pinned sources reproduce the dictionary and XPT audit", {
  testthat::skip_if(!nzchar(root), "Set PMXD_BENCH_DIR to verify the cached files.")
  corpus <- read_corpus(directory)
  testthat::expect_equal(sum(corpus$imports$status == "read"), 25L)
  testthat::expect_equal(sum(corpus$imports$status == "size_limit"), 2L)
  timed <- read_corpus(directory, panel = "timing")
  transfer <- read_corpus(directory, panel = "transfer")
  testthat::expect_equal(sum(timed$imports$status == "read"), 14L)
  testthat::expect_equal(sum(transfer$imports$status == "read"), 14L)
  location <- Sys.getenv("PMXD_OUTPUT", file.path(bench, "results"))
  testthat::expect_equal(
    rbind(reference_boundaries(timed), reference_boundaries(transfer)),
    read.csv(file.path(location, "timing_boundaries.csv"))
  )
  testthat::expect_true(all(vapply(corpus$excerpts, function(d) {
    identical(names(d), c("line", "location", "text"))
  }, logical(1))))
  audit <- audit_specs(directory)
  pilot <- subset(audit$sets, source == "PILOT")
  testthat::expect_equal(sum(pilot$bad_types), 0L)
  testthat::expect_equal(sum(pilot$over_length), 1L)
  testthat::expect_equal(sum(pilot$date_columns), 19L)
  testthat::expect_equal(sum(pilot$long_rows), 718L)
  testthat::expect_equal(sum(pilot$duplicate_keys), 0L)
  testthat::expect_equal(pilot$missing_keys, c(0, 11, 741, 0, 0))
  testthat::expect_equal(sum(audit$selected$matched), 28)
  testthat::expect_identical(audit$selected$case[audit$selected$hold], "S17")
})
