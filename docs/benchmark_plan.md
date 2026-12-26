# Benchmark priorities for pmxdchk

## What the current result means

The 115 constructed cases are a **regression suite**, not an estimate of
diagnostic accuracy. They include 69 cases with expected flags and 46 quiet
controls. All 41 checks have an explicit positive and negative expectation.
The four descriptive summaries are not checks. The two `nlme` datasets are
separate examples; they informed rule development and are not a holdout.

Count at the right level. One case can trigger several checks. The 91 expected
case/check flags specify 52 exact row sets, 16 subject ID sets and 23 targets
(study and period keys, variables, pairs or DVIDs). For example, `ids-reused` is
**one** injected defect, not six independent discoveries. The affected rows
of a duplicate check and the IDs of a mapping conflict are different targets.
An execution error fails the case. A watched check must run unless a skip
was explicitly expected. Unwatched skips do not establish a negative control.

Run `testthat::test_local(filter = "benchmark")` from the project root.
The tests and website share `score_benchmark()` in
`tests/testthat/helper-benchmark.R`. The Coverage table is generated from
`tests/testthat/helper-benchmark-cases.R`; consult it for current counts.

## 1. Increase depth before adding checks

At this snapshot, 14 checks have one explicit positive, 21 have one explicit
pass, and 11 have just one of each. Seven cases require 14 explicit skips.
The following contrasts are covered by the suite. Compare them in pairs,
and define the expected target before running each new case.

| Priority | Contrast | Expected evidence |
| --- | --- | --- |
| P0 | All TIME values unreadable vs one invalid time between two valid, decreasing times | Parsing flag in both; TIME-001 skips the first and identifies the decreasing row in the second. |
| P0 | Predose observation immediately before vs after a tied explicit dose | OBS-004 must respect input order. Include a second period with a different Cmax and a reset. |
| P0 | Simultaneous products in both orders, unmatched compartments vs explicit DRUGID | Verify the actual denominator, product-specific ADDL history and group sizes. Never count an unassessed sample as a negative. |
| P0 | Supplied TAD from the correct product vs the other product | TIME-005 must show the expected elapsed time and signed difference on the original row, including after endpoint selection. |
| P0 | Four matched dose levels vs a single hundredfold error | DOSE-008 checks the paired reference independently of the distribution rule. |
| P1 | Auxiliary EVID 2 grid vs a state-changing compartment switch | STRUCT-005 keeps both records in each pair; only the grid pair receives lower priority. |
| P1 | Log DV, inadequate group sizes and optional concentration review | Assert back-transformed normalized DV, a real skip below five records and disjoint high and medium flags. |
| P0 | Same ID in two studies vs globally unique IDs; same subject with two occasions | Check the full ID set for INT-001 and the affected occasion for OBS-006. A correct subject in the wrong period is not a full hit. |
| P0 | Dose and samples in different studies vs a blank label on the dose | A reused ID must not link different studies. A blank label alone must not split an unambiguous ID into two subjects. |
| P1 | Explicit extra doses vs an equivalent ADDL/II schedule, with and without reset | Compare time since dose and interval membership at observations, including an intervening explicit dose. A BLQ at a trough is not an internal gap. |
| P1 | Pooled studies at 4 vs 5 distinct subjects per matched time, with repeated assays | Extra assays cannot make an undersized group eligible. With no other comparable variables, INT-003 should skip the first. For eligible groups contrast a unit shift with proportional dose scaling. |
| P1 | Sparse design vs an isolated loss; one vs two samples in period 2 | Score the affected ID, period and quantifiable count. This check counts records across analytes. |
| P1 | BLQ with and without an LLOQ | Without a limit OBS-002 must skip; OBS-003 can still assess a trough. |

Next, prioritize clinically distinct cases over new variations of the same
fixtures: a separate analyte with sparse sampling, partial time coverage
within one study and mixed infusion conventions. Agree on the scope with
reviewers before treating these as errors. For mixed-result checks, test
which comparisons were made, not only the final status.

The 18 cases in `cases_external_review()` reproduce mechanisms from the
[external comparison](external_validation_comparison.md), not study rows.
They include six explicit priority assertions and six sets of numerical
evidence. The same case settings are used for scoring and the review site.
Reviewers should distinguish a correct discrepancy from an established
clinical error. The six studies are now development data, not a holdout.

## 2. Measure independent review performance

1. Split by originating study or simulation family **before** tuning, keeping
   all mutations of a base dataset on the same side. Include sparse and rich
   sampling, infusions, resets, multiple analytes and pooled studies. Publish
   only synthetic or redistribution-cleared inputs.
2. Have two reviewers independently mark the affected units and rationale
   before seeing the package output, case title, changed rows or other votes.
   Adjudicate disagreements. Freeze the data, thresholds, reference labels
   and case versions before evaluating the holdout. Separate confirmed
   defects, defensible review signals, acceptable patterns and indeterminate
   cases. Do not count an unreviewed record as a true negative.
3. Keep a data-only track and a separate protocol/specification track.
   In the latter, require a source section, the extracted rule and human
   confirmation. An unspecified sampling window is not a data-only failure.
4. Per check and design stratum, report eligible units, skips by reason,
   errors, missed targets and extra targets. For adjudicated defects report
   precision and recall at the declared unit, with raw numerators and
   denominators. Leave undefined ratios blank. Report reviewer workload as
   distinct subjects requiring review per 100 subjects and median review
   time. Do not pool records, subjects and studies in one accuracy score.

The public queue versions drafts and decisions. Opening GitHub's composer
is not publication. Only published reviews of the current version count.
The queue prioritizes reworked cases for returning reviewers, then cases
awaiting a second opinion. Run `node --test dev/benchmark/review.test.js`
to check the offline reviewer flow.

## 3. Keep runtime separate from correctness

Use the same R version, dependencies and machine for both revisions. Run each
in a fresh R session. This local workload measures the engine only, excluding
file parsing, Shiny, plots and report rendering:

```r
pkgload::load_all(quiet = TRUE)
source("tests/testthat/helper-benchmark.R")
base <- bench_pooled()
copies <- 600L
d <- base[rep(seq_len(nrow(base)), copies), ]
d$ID <- d$ID + rep(30L * (seq_len(copies) - 1L), each = nrow(base))
d$USUBJID <- paste(d$STUDYID, d$ID)
d$NTIME <- d$TIME
rownames(d) <- NULL
invisible(run_nmpk_checks(d[seq_len(nrow(base)), ]))
elapsed <- replicate(3, {
  t <- system.time(f <- run_nmpk_checks(d))
  stopifnot(!any(f$status == "error"))
  unname(t["elapsed"])
})
list(rows = nrow(d), subjects = length(unique(d$ID)),
     seconds = elapsed, median_seconds = median(elapsed))
```

The Windows comparison (R 4.5.2, 198,000 rows, 18,000 subjects) used one
timed run per fresh R process, with the warm-up above. Order: AB, BA, AB.

| Revision | Elapsed seconds | Median |
| --- | --- | --- |
| A: `0d339c2` | 6.28, 6.42, 6.28 | 6.28 s |
| B: revised checks before external revalidation | 5.63, 5.30, 5.30 | 5.30 s |

The median was 15.6% lower on this workload. All 38 check statuses matched
by ID in every pair: 26 completed without flags, 12 skipped, no errors.
This is a local observation, not a release threshold. For release testing,
measure peak memory separately and add irregular actual times, wide inputs,
many occasions and overlapping schedules. Check that speedups are not caused
by more skipped comparisons.

A separate Windows replay against `2a2fac9` on the same 198,000-row
workload measured 7.61, 7.37 and 5.58 s before, and 7.53, 7.61 and 5.36 s
after (medians 7.37 and 7.53 s). These timings overlap with other test
processes; the difference is smaller than the observed run-to-run spread.
All 38 original check IDs and statuses matched. The three new checks skipped
because this fixture has no TAD, paired amount or optional review band.
