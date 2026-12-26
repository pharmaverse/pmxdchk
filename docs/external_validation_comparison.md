# PK rule revalidation: before and after

**26 December 2026 | Six public studies | [Frozen baseline 2a2fac9](https://github.com/pharmaverse/pmxdchk/commit/2a2fac9c35f06e616626a7c3d826e815df138a6f) | [Engine fingerprints](../dev/benchmark_external/comparison/environment.csv)**

The revised rules matched the correct dose for all 191 combination-therapy samples and identified all 143 discrepancies in supplied time after dose. The 11 consistency challenges retained all 2,002 hits. Detecting smaller concentration errors still depends heavily on the chosen review threshold.

This is a paired rerun on the studies that informed the changes, not a new holdout or a measure of clinical accuracy. No AI model, protocol, source ADaM/SDTM or external data specification was used. An independent calculation can establish a discrepancy between two fields, not which field is wrong.

## Main results

| Endpoint | Frozen | Revised default | With extra input or review |
|:---|---:|---:|:---|
| Original 38 checks completed on as-read files | 82 / 228 | 116 / 228 | 130 / 228 after selecting PK YTYPE |
| Incorrect dose amount references, original order | 101 / 191 | 0 / 191 | No manual split needed here |
| Incorrect first-dose indicators | 53 / 191 | 0 / 191 | No manual split needed here |
| TAD differences retrieved, tolerance 0.01 | No dedicated rule | 143 / 143 | Review the clock convention |
| Consistency faults detected | 2,002 / 2,002 | 2,002 / 2,002 | No change |
| First dose multiplied by 100 | 201 / 210 | 201 / 210 | 210 / 210 with paired amount in one study |
| DV multiplied by 10, same sample set | 634 / 2,793 | 635 / 2,793 | 1,930 / 2,793 with secondary review |

The revised catalogue has **41 checks and four summaries**. The three additions are CORE-TIME-005, CORE-DOSE-008 and CORE-OBS-007. Summaries are never in the denominators. A completed check means pass or flag; it does not imply that all records were assessed.

## Import and coverage

All six [input files](../dev/benchmark_external/sources.csv) passed the original checksums. The adapters and primary error injections were held fixed. The reference was loaded from a temporary Git archive and all 16 original result tables were independently reproduced, excluding environment metadata. No patient rows are included in the exported tables.

| Study | PK subjects | As read, old | As read, new | PK selected, new | Mapped flags, old to new |
|:---|---:|---:|---:|---:|---:|
| Tobramycin | 97 | 14 | 21 | 21 | 2 to 2 |
| Veralipride | 12 | 5 | 18 | 18 | 1 to 1 |
| Theophylline | 12 | 8 | 21 | 21 | 1 to 1 |
| Remifentanil | 65 | 8 | 8 | 22 | 1 to 1 |
| Ceftolozane + tazobactam | 13 | 24 | 24 | 24 | 3 to 2 |
| Nimotuzumab | 12 | 23 | 25 | 25 | 1 to 2 |
| **Total** | **211** | **82** | **117** | **131** | **9 to 9** |

The as-read columns use each version's own catalogue (38 vs 41). Of the 35 additional completions, 34 are existing checks and one is the new TAD rule. Selecting `pk_ytype = 1` for remifentanil removes 3,989 non-PK observations. It is **not** an automatic inference. After that choice the six core columns matched the curated PK tables in all six studies. Missing source fields are still flagged when events or MDV can be derived.

On identical mapped PK inputs (8,250 rows, 3,125 observations), the original run had 121 passes, nine flags and 98 skips; the candidate had 122 passes, nine flags and 115 skips, with zero errors. **227 of 228** shared study/check combinations retained their status, count and linked rows or subjects. This comparison does not include priority. The new TAD rule adds one alert while a prior concentration alert loses eligibility. The total study-specific subjects linked to at least one flag rose from 18 to 25. The new catalogue ran 27 of 41 checks at least once on these unmodified PK tables.

## Dose and timing

**Combination therapy.** The [study dictionary](https://github.com/pokunska/ceftolozane-tazobactam/blob/bff0e631874dc5d9281741f20825a0f8ca5521af/data/derived/lookup.yml) links the two products to compartments 1 and 3. Fourteen unequal simultaneous dose pairs were compared with an independently expanded ADDL/II schedule. Each row order is a separate check on the same 191 observations.

| Mismatches | Original order, old | Reversed, old | Original order, new | Reversed, new |
|:---|---:|---:|---:|---:|
| Reference amount | 101 | 90 | 0 | 0 |
| First vs later dose | 53 | 53 | 0 | 0 |
| Time since dose | 0 | 0 | 0 | 0 |

The previous concentration alert belonged to five records from three subjects. The corrected first-dose grouping leaves four records from three subjects, below the minimum of five. **It was not assessed, not cleared.** Across both products, eligible records fell from 179 to 164 of 191. The candidate matched separate drug runs. Use a shared `DRUGID` for documented product links, especially when dosing and measured compartments differ. A single depot can serve several measured compartments. A CMT-based design signal does not supply missing DVIDs or prove product identity.

All **22 auxiliary event records** (11 pairs, eight subjects) remained flagged. They differ only by `NUM` and have EVID 2 and MDV 1. Their priority changed from High to Medium. Duplicate doses, observations, conflicting values and compartment switches are not covered by this downgrade. No row was deleted.

**Nimotuzumab.** One documented event per subject and occasion provided a separate reference for dose start. Of 321 observations, 143 differed by more than 0.01 hour across nine subjects and 72 subject-occasions. Of those, 126 differed by over 24 hours. The candidate matched the exact 143 rows with no extras. Replacing supplied TAD by elapsed time in a diagnostic copy changed only CORE-TIME-005. Confirm time origin, units, predose order, infusion start vs end and actual vs nominal time. This is a consistency check, not a protocol window.

**Optional paired amount.** In this file, `DOS` equaled `AMT` on all 120 original doses. With `mapping = c(PLANAMT = "DOS")` there were no reference discrepancies at baseline. On the same 12 altered first doses, CORE-DOSE-002 detected 3 and CORE-DOSE-008 detected 12. Counting their union here and retaining 198/198 hits elsewhere yields 210/210. This relies on the reference staying unchanged. It does not demonstrate that `DOS` is a planned dose or that an intentional reduction is wrong.

## Concentration stress

The first positive observation per subject was perturbed in a full-engine run. Five studies had interpretable linear scales. The same 199 subjects contributed to each row. Nimotuzumab was excluded from these concentration conclusions: assuming a natural-log transformation changes the high outlier count from zero to two, but the scale is not independently established. The package never guesses it.

| First sample | Frozen | Revised default |
|:---|---:|---:|
| DV x10 | 32 / 199 | 35 / 199 |
| DV x100 | 176 / 199 | 174 / 199 |
| DV /100 | 168 / 199 | 167 / 199 |

For the exploratory **all-sample** comparison, each positive DV was changed individually and the actual rule rerun at the altered row. Of 2,804 positive samples, the default-only comparison excludes three pre-existing positives in either version, leaving 2,801. Including the optional tier excludes the union of 11 pre-existing flags, leaving **2,793 identical targets**. Insufficient groups remain in the denominator as non-detections. These analyses overlap the first-sample run.

| Same 2,793 targets | Frozen high | Revised high | Additional medium | Revised combined |
|:---|---:|---:|---:|---:|
| DV x10 | 634 (22.7%) | 635 (22.7%) | 1,295 | 1,930 (69.1%) |
| DV x100 | 2,409 (86.3%) | 2,400 (85.9%) | 344 | 2,744 (98.2%) |
| DV /100 | 2,413 (86.4%) | 2,407 (86.2%) | 342 | 2,749 (98.4%) |

On the 2,801 default-only targets, the corresponding hit counts were 635 to 636, 2,413 to 2,403 and 2,421 to 2,415. The four single-product studies did not change. Correcting combination histories reduced coverage. On the three-way comparison set, 2,773 targets were assessable before and 2,759 after. The combined tier gained 1,298, 344 and 342 hits and lost 2, 9 and 6 respectively. Every lost hit was in a group now below five records.

## Review workload

`thresholds = list(review_nmad = 3)` activates a separate medium band above 3 and up to 5 robust deviations. It does not lower the primary cutoff for concentration, dose or sampling checks. It is disabled by default. The improvement in combined detection comes primarily from this lower threshold, **not** a more accurate default classifier. The earlier exploratory 3-MAD run already detected 1,932 of 2,793 tenfold changes.

| DV x10 by study | Targets | Frozen high | Revised high | Revised combined | Extra baseline rows |
|:---|---:|---:|---:|---:|---:|
| Tobramycin | 322 | 55 | 55 | 183 | 0 |
| Veralipride | 172 | 98 | 98 | 146 | 6 |
| Theophylline | 118 | 97 | 97 | 106 | 1 |
| Remifentanil | 1,992 | 361 | 361 | 1,369 | 0 |
| Ceftolozane + tazobactam | 189 | 23 | 24 | 126 | 1 |

In the five unmodified datasets, the new high tier flagged two concentrations and the optional band added eight distinct observations. The old high tier flagged three. These are **review counts, not false positives**. The dense remifentanil study contributes 71% of paired samples. Giving each of the 199 subjects equal weight, the x10 proportions were 23.7%, 23.7% and 67.0% respectively. Performance differs substantially by study. A within-study rule cannot detect a whole file scaled by a constant without external information.

### A lower-workload option

The following post hoc comparison uses the same 2,793 targets and holds the primary cutoff at 5. Workload is measured on the unaltered records in the five studies, not on injected trials. Newly linked subjects were not flagged by **any** default check before adding the medium band.

| Secondary cutoff | x10 hits | x100 hits | /100 hits | Extra rows | Newly linked subjects |
|:---|---:|---:|---:|---:|---:|
| Off (default) | 635 (22.7%) | 2,400 (85.9%) | 2,407 (86.2%) | 0 | 0 |
| 4 MAD | 1,236 (44.3%) | 2,662 (95.3%) | 2,656 (95.1%) | 2 | 1 |
| 3 MAD | 1,930 (69.1%) | 2,744 (98.2%) | 2,749 (98.4%) | 8 | 4 |

At 4 MAD both extra records belonged to one person. At 3 MAD the eight records belonged to five people, one already flagged elsewhere. Thus the number of subjects with any finding in these five cohorts was 16 by default, 17 at 4 MAD and 20 at 3 MAD. The [workload export](../dev/benchmark_external/comparison/review_tradeoffs.csv) repeats unmodified counts by challenge; count each study once. Consider 4 for a limited exploratory review or 3 for a wider search. Neither threshold is a validated operating point.

## Regression safeguards

The six studies contributed 2,845 full-engine trials across 15 scenarios, including the engineering-only nimotuzumab concentration runs. One already-flagged dose was excluded. No target skipped, no rule errored and the unchanged consistency scenarios retained 2,002/2,002 hits. All 14 controls preserved status, counts and linked evidence for 308 initially completed checks. These include recoding identifiers, uniform concentration scaling, unit conversion and reversing simultaneous dose pairs.

The [compatibility replay](../dev/benchmark_external/compatibility.R) compared all 38 original checks on 97 historical constructed cases, two real examples and two built-in datasets. All **3,838** shared results retained their status, severity, unit, count, affected rows, subject IDs and summary targets. This does not imply identical wording or intermediate calculations. For instance, two simultaneous routes with one matching measured endpoint and no scheduled repeats have a shared time origin but no unique denominator. The revised engine can compare raw concentrations in this case without normalizing to the last row.

The [review suite](benchmark_plan.md) adds 18 synthetic cases, for 115 constructed cases covering all 41 checks, plus two separate real-data examples. It verifies row sets, group sizes, reference amounts, dose-normalized values, expected time, priorities and intentional skips. Natural findings still need independent adjudication. New studies with censoring, reset events, several products, sparse sampling and integrated IDs are needed before retuning defaults.

[Original report](external_validation.md) / [Reproduction](../dev/benchmark_external/README.md) / [Common checks](../dev/benchmark_external/comparison/common_checks.csv) / [Primary trials](../dev/benchmark_external/comparison/challenges.csv) / [Paired samples](../dev/benchmark_external/comparison/paired_samples.csv) / [Targeted probes](../dev/benchmark_external/comparison/targeted_probes.csv)
