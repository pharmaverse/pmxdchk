# External validation of pmxdchk rules

**Six public human PK datasets | 26 December 2026 | [Engine 2a2fac9](https://github.com/pharmaverse/pmxdchk/commit/2a2fac9c35f06e616626a7c3d826e815df138a6f)**

The engine located all 2,002 injected consistency faults in the 11 tested scenarios. It was less sensitive to isolated concentration errors: only 635 of 2,801 tenfold increases were flagged. Treat distribution checks as review aids, not as evidence that an unflagged value is correct.

The two most important findings came from unmodified files: a combination therapy could use the wrong reference dose, and a supplied time-after-dose column disagreed with event times without raising a dedicated alert. Neither requires an AI model to investigate.

## Study coverage

The six files contained **211 study-specific subjects, 8,250 PK event-table rows and 3,125 PK observations** after mapping. They include 1,968 explicit dose rows and 3,157 other events. Scheduled repeats were not counted as explicit doses. No clinical adjudication or subject-level source verification was available.

| Study | Subjects | PK observations | As read | Mapped | Flags | Skips | Subjects flagged |
|:---|---:|---:|---:|---:|---:|---:|---:|
| Tobramycin | 97 | 322 | 14 | 21 | 2 | 17 | 5 |
| Veralipride | 12 | 179 | 5 | 18 | 1 | 20 | 1 |
| Theophylline | 12 | 120 | 8 | 21 | 1 | 17 | 1 |
| Remifentanil | 65 | 1,992 | 8 | 22 | 1 | 16 | 1 |
| Ceftolozane + tazobactam | 13 | 191 | 24 | 24 | 3 | 14 | 9 |
| Nimotuzumab | 12 | 321 | 23 | 24 | 1 | 14 | 1 |
| **Total** | **211** | **3,125** | **82** | **130** | **9** | **98** | **18** |

"As read" and "Mapped" count completed checks (pass or flag) out of 38 per study. The last three columns refer only to mapped inputs. One flag means one study-rule combination, not one bad row. Subjects are deduplicated within study, never across studies. No checks errored in either pass.

Automatic R mapping gave 73 passes, 9 flags and 146 skips. Four files lacked at least one canonical input. Minimal PK adapters gave **121 passes, 9 flags and 98 skips**. The identical flag totals hide a change in which checks ran. The as-read pass is an import diagnostic, not a Shiny workflow completion rate. Neither the engine nor the adapters assessed against an external protocol, data specification or source ADaM/SDTM.

## Known faults

Each trial changed one copy of the study and reran the full engine. The predeclared target was the first eligible record per subject, the affected subject, or the TIME parse-error count. A different alert got no credit. One already-flagged dose was excluded. There were **2,845 scored trials, zero execution errors and zero target-rule skips**. Results are not independent trials of clinical sensitivity.

| Perturbation | Designated rule | Hits / tested |
|:---|:---|---:|
| Invalid EVID | STRUCT-003 | 211 / 211 |
| Non-numeric TIME | STRUCT-002 | 211 / 211 |
| Exact duplicate, both rows | STRUCT-005 | 211 / 211 |
| Backward TIME within occasion | TIME-001 | 211 / 211 |
| Zero dose amount | DOSE-001 | 211 / 211 |
| Missing observed DV | OBS-001 | 211 / 211 |
| Subject without doses | DOSE-003 | 211 / 211 |
| Subject without observations | DOSE-004 | 211 / 211 |
| Invalid infusion RATE | DOSE-006 | 90 / 90 |
| Zero II with positive ADDL | DOSE-005 | 13 / 13 |
| SS on an observation, versus an all-zero SS control | DOSE-007 | 211 / 211 |
| **Consistency subtotal** | **11 scenarios** | **2,002 / 2,002** |
| First dose amount multiplied by 100 | DOSE-002 | 201 / 210 |

Rule IDs omit the `CORE-` prefix. The consistency scenarios target known violations of the implemented contracts. They do not test every branch of each rule. In 440 of those runs at least one other previously unflagged check also raised a flag. For example, invalid TIME may also create a missing value. This is not a false-positive count.

**All nine missed dose increases occurred in the four-level nimotuzumab study.** Only 3 of 12 altered first doses were detected, all from the highest dose level. In the original file, `DOS` equaled `AMT` on 120 of 120 dose records. An optional, user-confirmed planned-versus-recorded dose comparison would identify all 12 artificial discrepancies here. It is not a general equality constraint: reductions, titration and weight-based dosing may be intentional.

## Concentration sensitivity

Five files had interpretable concentration scales. The nimotuzumab file was excluded from the main DV comparison because the distribution does not document the transformation. The first-sample column is the prespecified full-engine test. The all-sample analysis is a post hoc robustness check: each positive, previously unflagged sample was changed separately using the original `CORE-OBS-005` implementation, not a fitted classifier.

| Perturbation | First positive per subject | All samples | Record-weighted | Subject-weighted |
|:---|---:|---:|---:|---:|
| DV multiplied by 10 | 32 / 199 | 635 / 2,801 | 22.7% | 23.6% |
| DV multiplied by 100 | 176 / 199 | 2,413 / 2,801 | 86.1% | 81.8% |
| DV divided by 100 | 168 / 199 | 2,421 / 2,801 | 86.4% | 80.1% |

Of 2,804 positive observations, three were already flagged and excluded. Of the remaining 2,801, twenty fell outside groups with at least five observations. These are counted as not detected, not passes. For the tenfold increase, **2,146 misses were in assessed groups**; insufficient sample size explains only 20 more. The subject-weighted column averages each person's detection fraction. The all-sample runs include the first samples and must not be added to the primary trials.

| Study | Eligible samples | DV x10 | DV x100 | DV /100 |
|:---|---:|---:|---:|---:|
| Tobramycin | 322 | 55 | 229 | 227 |
| Veralipride | 178 | 98 | 166 | 166 |
| Theophylline | 119 | 98 | 113 | 113 |
| Remifentanil | 1,992 | 361 | 1,746 | 1,758 |
| Ceftolozane + tazobactam | 190 | 23 | 159 | 157 |

The studies differed substantially. For a tenfold increase, detection ranged from 23/190 in the combination study to 98/119 for theophylline. The dense remifentanil study contributed 71% of the samples. Multiplying **every** DV by a constant left baseline flag sets unchanged. A within-dataset outlier test cannot establish absolute units or detect a uniformly mis-scaled file.

## Threshold trade-off

This exploratory rerun changed only the concentration rule cutoff, not the shipped defaults. The same 2,793 targets were used for all three cutoffs, excluding all 11 samples flagged at any cutoff. This is why the default numerator differs slightly from the previous table. Baseline counts refer to all 2,804 positive samples in the five studies.

| Robust cutoff | Natural concentration flags | DV x10 | DV x100 | DV /100 |
|:---|---:|---:|---:|---:|
| 5 MAD, default | 3 | 634 (22.7%) | 2,409 (86.3%) | 2,413 (86.4%) |
| 4 MAD | 5 | 1,243 (44.5%) | 2,674 (95.7%) | 2,664 (95.4%) |
| 3 MAD | 11 | 1,932 (69.2%) | 2,758 (98.7%) | 2,760 (98.8%) |

The cutoff is applied to absolute deviations from the group median divided by the scaled median absolute deviation of log dose-normalized concentrations. Lower cutoffs increase review workload. The extra natural signals have no truth labels. Retain the default pending blinded review on fresh studies. A secondary review tier can be evaluated separately; the package setting is also shared with other rules.

## Natural findings

The nine study-rule alerts fall into four distinct review categories. None is treated as a clinically adjudicated error.

| Review category | Study and check | Evidence and interpretation |
|:---|:---|:---|
| Limited information | Tobramycin and nimotuzumab, OBS-006 | Four subjects in a sparse sampling study and one subject-occasion in a repeat-dose study had fewer than two eligible observations. These are coverage prompts, not automatic exclusions. |
| Unusual covariates | Tobramycin and combination therapy, COV-004 | One weight value in each file crossed a distribution fence. Neither triggered the implausible-value rule. Check source units and population context before changing either. |
| Distribution signals | Veralipride, theophylline and combination therapy, OBS-005; remifentanil, DOSE-002 | One concentration in each of three studies and one dose in the infusion study. The veralipride study describes double peaks, but that does not establish the cause of its flag. See the cross-checks below. |
| Duplicate keys | Combination therapy, STRUCT-005 | All 22 rows were 11 pairs of `EVID=2`, `MDV=1` events in eight subjects. Each pair differed only by record number (`NUM`). Zero observation or dose duplicates. The key collision is real; severity should reflect event type and whether it changes model state. |

The [R remifentanil distribution](https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/Remifentanil.html) matched all 1,992 observed concentrations by subject and time. Summed interval amounts and peak rates also matched all 65 infusions, including the flagged one. The [R theophylline distribution](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/Theoph.html) reproduced all 120 post-dose concentrations, including the flag, and has 12 additional observations at time zero. These are alternative distributions of the same studies, not independent replications of the assays.

## Two actionable gaps

### Combination therapy

The [authors' data dictionary](https://github.com/pokunska/ceftolozane-tazobactam/blob/bff0e631874dc5d9281741f20825a0f8ca5521af/data/derived/lookup.yml) identifies `CMT=1` and `CMT=3` as the two drugs. Fourteen simultaneous dose pairs carry different amounts. An independent event schedule, expanded from `ADDL/II` for each drug, matched all 191 elapsed times. The reference **amount** and **first-dose indicator** did not always agree.

| Dose rows | Drug-matched reference | Engine reference | Amount mismatches | First-dose mismatches |
|:---|---:|---:|---:|---:|
| Original, CMT 1 | 2,000 | 1,000 | 101 / 101 | 27 |
| Original, CMT 3 | 1,000 | 1,000 | 0 / 90 | 26 |
| Reversed, CMT 1 | 2,000 | 2,000 | 0 / 101 | 27 |
| Reversed, CMT 3 | 1,000 | 2,000 | 90 / 90 | 26 |

The engine selected the last simultaneous dose regardless of drug. That doubled the normalized values for CMT 1 in original order. Reversing dose order changed all reference amounts but did **not** change the final set of flags: a constant within-group multiplier cancels on the log-deviation scale. Adding documented `DVID` and `ANALYTE` labels activated multi-analyte inference and checks CMP-002/003, but did not fix the reference.

A diagnostic reconstruction reproduced the engine's original outlier rows in all six studies. Correcting the amount alone retained the combination alert. Correcting the first-dose grouping reduced its comparison set from five observations in three subjects to four observations in three subjects, below the default minimum. The result was **not evaluated**, not a negative finding. Separately running each drug also removed this alert. Across both drugs, assessable observations fell from 179 to 164.

**Recommendation:** accept an explicit drug-to-dose mapping for multi-product datasets. If mapping is ambiguous, show the ambiguity and avoid presenting a guessed normalized DV as reliable. Do not universally join by CMT: a depot dose and plasma measurements can legitimately use different compartments. Report distinct subjects as well as record counts in each comparison group.

### Supplied time after dose

The [nimotuzumab dictionary](https://nlmixr2.github.io/nlmixr2data/reference/nimoData.html) labels `TAD` as time after dose. Every observation followed an explicit infusion start. The most recent preceding dose and the same-occasion dose agreed for all 321 observations. Both independent calculations agreed with the engine's internal elapsed times.

- **143 of 321** supplied TAD values differed by more than 0.01 hour, in 72 subject-occasions across nine subjects. Of these, **126 differed by more than 24 hours**. Eight dose records also had nonzero TAD.
- Replacing observation TAD with recomputed values on a diagnostic copy changed zero check outcomes. No current check directly reconciles the supplied field to event history.
- A [secondary analysis of the identical file hash](https://daikikumakura.github.io/writing/nimotuzumab-poppk-en.html) describes log concentrations and the same number of TAD differences. Using `exp(DV)` only on observations in a sensitivity run changed the number of concentration flags from zero to two. No back-transformation was used in the primary run.

**Recommendation:** offer an optional TAD reconciliation rule that requires a confirmed time origin and units. Respect resets, additional doses, infusion start versus end, and tied predose rows. Report discrepancies for review; neither the original time nor the supplied TAD is established as the erroneous field.

## Scope and limits

Only **26 of the 38** checks ran in at least one of the six mapped baselines. None of the following had natural baseline coverage:

| Missing context | Rule IDs without baseline coverage |
|:---|:---|
| Reset dose, nominal time, steady state | STRUCT-007, TIME-004, DOSE-007 |
| Censoring and BLQ profiles | OBS-002, OBS-003 |
| Character/numeric mappings and DVID | COV-002, CMP-002, CMP-003 |
| Integrated studies | INT-001, INT-002, INT-003 |
| Exclusion reasons | MR-001 |

Introducing an SS field in a challenge or deriving DVID in a probe is not evidence of natural coverage. The 14 control transformations preserved all 306 initially completed rule outcomes, including flagged row or subject sets. They included subject recoding, uniform DV rescaling, minutes-to-hours with rate conversion, and simultaneous dose reversal. Stable final flags do not guarantee correct intermediate calculations.

This is a developer-run challenge on public secondary distributions, not a blinded study of clinical defects. Known development series were excluded. Missing data specifications, concentrated sampling in one study, small cohorts, shared subjects across challenges and unknown source transformations limit generalization. Neither the unaltered files nor the injected trials establish clinical sensitivity, precision or specificity.

## Sources and adapters

The [input manifest](../dev/benchmark_external/sources.csv) pins all six downloads by SHA-256. Files were selected for traceability, actual administration and PK observations, and absence of known use in rule development. The [development history](https://github.com/pharmaverse/pmxdchk/blob/2a2fac9c35f06e616626a7c3d826e815df138a6f/NEWS.md#L130) identifies four series excluded here: quinidine, phenobarbital, warfarin and mavoglurant. These public files are not certified copies of clinical submissions.

| Study distribution | Source context | PK event adapter |
|:---|:---|:---|
| [Tobramycin](https://monolixsuite.slp-software.com/monolix/2024R1/tobramycin-data-set) | [Aarons et al.](https://pmc.ncbi.nlm.nih.gov/articles/PMC1379949/), repeated bolus and sparse observations | CP to DV, DOSE to AMT, CLCR to CRCL. Retain EVID. |
| [Veralipride](https://monolixsuite.slp-software.com/monolix/2024R1/veralipride-data-set) | [Plusquellec et al.](https://pubmed.ncbi.nlm.nih.gov/3668801/), single oral dose | Y to DV. Use the 179 available observations, not an assumed complete schedule. |
| [Theophylline](https://monolixsuite.slp-software.com/monolix/2024R1/theophylline-data-set) | Upton study, single oral dose | CONC to DV, WEIGHT to WT. Do not import extra time-zero samples. |
| [Remifentanil](https://monolixsuite.slp-software.com/monolix/2024R1/remifentanil-data-set) | [Minto et al.](https://pubmed.ncbi.nlm.nih.gov/9009935/), short IV infusions and EEG | Retain doses and YTYPE 1; remove 3,989 EEG rows only in the PK pass. Preserve minutes and RATE. |
| [Ceftolozane + tazobactam](https://github.com/pokunska/ceftolozane-tazobactam/tree/bff0e631874dc5d9281741f20825a0f8ca5521af) | Authors' model repository, critical care combination therapy | Keep all events. BW to WT and CRE to CREAT. PCT is not used as a QC covariate. No inferred drug mapping in the baseline. |
| [Nimotuzumab](https://nlmixr2.github.io/nlmixr2data/reference/nimoData.html) | [Rodriguez-Vera et al.](https://pubmed.ncbi.nlm.nih.gov/25760761/), repeated infusions, ten occasions | WGT to WT and HGT to HT. Preserve observed DV and TAD. No CMT in the downloaded object. |

For the three files without EVID, administration and observation rows were mutually exclusive and a finite AMT identified a dose. Missing MDV columns were derived from EVID. No rows were reordered, no concentrations were imputed and no event dates were inferred. File counts take precedence over planned schedules in source descriptions.

## Next validation

1. Add two regression cases for simultaneous unequal doses and for supplied TAD inconsistent with dose history. Check reference values and record-level eligibility, not just final flags.
2. Separate event-grid duplicate keys from duplicated doses and observations. Surface skipped records, denominators and user-confirmed DV scale before statistical review.
3. Seek fresh studies with explicit censoring, planned versus actual dosing, reset periods and integrated-study identifiers. Obtain independent review of natural alerts and a sample of unflagged records before changing severity thresholds.

[Protocol](../dev/benchmark_external/protocol.md) / [Reproduction instructions](../dev/benchmark_external/README.md) / [Per-rule results](../dev/benchmark_external/results/rules.csv) / [Primary challenges](../dev/benchmark_external/results/challenges.csv) / [Sample sensitivity](../dev/benchmark_external/results/sample_stress.csv) / [Threshold comparison](../dev/benchmark_external/results/thresholds.csv)
