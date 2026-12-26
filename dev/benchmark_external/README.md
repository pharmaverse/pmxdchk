# External rule-engine validation

Read the [paired comparison](../../docs/external_validation_comparison.md)
or its [offline HTML version](../../docs/external_validation_comparison.html).
The [original report](../../docs/external_validation.md) and
[original HTML](../../docs/external_validation.html) describe the frozen
baseline. The public review queue uses only synthetic cases inspired by
the discrepancies. No study files or model calls are added to the demo.

## Reproduce

Run from a repository root whose Git history includes [2a2fac9](https://github.com/pharmaverse/pmxdchk/commit/2a2fac9c35f06e616626a7c3d826e815df138a6f).
The baseline loader verifies the fingerprint of DESCRIPTION, NAMESPACE
and the R files (UTF-8 text, normalized line endings, C sort). If the
working tree differs it loads a temporary `git archive`, leaving the
checkout untouched. `run.R --verify` recomputes the original tables
without writing them; omit the flag only to regenerate `results/`.
`compare.R` runs the new evaluation into `comparison/` and records the
candidate hash. The comparison tests deliberately reject stale snapshots.

Install pmxdchk's regular dependencies plus `pkgload`, `digest`, `nlme` and `testthat`. Only HTML rendering requires `commonmark`. See [recorded versions](results/environment.csv). Use a clean R session. These scripts are not part of the Shiny runtime or package tests.

**Offline verification** needs no study files or network. The tests check the scoring logic on small fixtures, schedule expansion, denominators, agreement of first-record and full-sample scoring, and aggregate snapshots. The HTML renderer uses the report Markdown and local aggregates.

```sh
Rscript --vanilla dev/benchmark_external/test-validation.R
Rscript --vanilla dev/benchmark_external/test-comparison.R
Rscript --vanilla dev/benchmark_external/compatibility.R
Rscript --vanilla dev/benchmark_external/render.R
```

**Full reproduction** requires the six downloads in [sources.csv](sources.csv). Review each provider's terms before downloading. The default cache is the R session's temporary directory. To opt in from PowerShell, run the following in a new shell:

```powershell
$env:PMXD_EXT_DIR = Join-Path $env:TEMP "pmxdchk-external"
$env:PMXD_EXT_FETCH = "yes"
Rscript --vanilla dev/benchmark_external/run.R --verify
Rscript --vanilla dev/benchmark_external/compare.R
Rscript --vanilla dev/benchmark_external/review-tradeoff.R
Rscript --vanilla dev/benchmark_external/test-validation.R
Rscript --vanilla dev/benchmark_external/test-comparison.R
Rscript --vanilla dev/benchmark_external/render.R
```

On POSIX, set `PMXD_EXT_DIR` to a temporary directory and export
`PMXD_EXT_FETCH=yes` before the same R commands. Only the pinned inputs
are downloaded. No credentials, AI endpoint, uploads or patient-level
outputs are required. Each full run can take several minutes.

To use an offline cache, set `PMXD_EXT_DIR` to a directory **outside the repository** with files named per the manifest. Omit `PMXD_EXT_FETCH`. Checksums are enforced before parsing, including before loading the R data object. The two tab-delimited files use local CSV filenames because delimiter detection is content-based. Do not substitute another version if an upstream link expires. The six studies are not redistributed here.

## Design

- [Protocol](protocol.md): initial design fixed after layout and rule inspection, before performance scoring. No public preregistration or independent adjudication is implied.
- [Inputs](inputs.R): pinned files, event count assertions and PK-only adapters. No imputation or sorting of baseline rows.
- [Baseline](baseline.R): automatic mapping versus PK events. Exclude descriptive summaries from the 38-check denominator. Study type is descriptive; actual check execution depends on prerequisites and fields.
- [Challenges](challenges.R): isolated, full-engine perturbations with targeted evidence. A zero eligible subgroup produces no row. Exclude pre-existing target positives. `other_flag_runs` counts runs where an additional previously unflagged rule becomes positive, not all changes within existing positive rules.
- [Probes](probes.R): compare recoding and unit controls at the row/subject level and construct an independent dose schedule specific to the combination study. The DV multiplication control on nimotuzumab is numerical only, not an assertion about units.
- [Coverage](coverage.R): reconstruct comparison groups and original hit sets. Attribute the combination signal to amount versus first-dose classification using a diagnostic calculation, not a modified engine.
- [Cross-checks](crosschecks.R): follow-up duplicate, mapping, TAD, DV scale, dose-level and alternate distribution audits. TAD uses an exploratory 0.01-hour tolerance; this is not a clinical reference limit. `DOS` is not assumed to be a validated planned dose.
- [All samples](all_samples.R): post hoc full-sample stress and 3/4/5 MAD comparisons using the original concentration rule directly. First-target results must reproduce the full-engine results. The shared subset excludes the union of pre-existing concentration alerts at all cutoffs. The nimotuzumab original DV perturbations are engineering checks only and excluded from concentration conclusions.
- [Comparison](compare.R) and [paired scoring](paired.R): load the two
  engines in sequence. Match clinical tables by original row position or
  by subject before aggregation. Replay both versions' actual concentration
  rules. Exclude the union of original alerts for each comparison, never
  a record just because its comparison group became too small. Count
  additions and losses separately. This is a post-development rerun.
- [Compatibility](compatibility.R): replay the 97 original constructed
  cases, two real examples and two built-in datasets from the frozen
  revision under both engines. Compare status, severity, units, counts,
  affected rows, subject IDs and declared summary targets. Exclude wording,
  new evidence fields and the three additional checks.
- [Workload](review-tradeoff.R): on the same five studies and unflagged
  targets, compare a secondary cutoff of 4 with the 3-MAD run. Count
  unmodified rows, subjects and newly linked subjects separately. These
  workload counts repeat across perturbations. Count them once per study.

## Aggregate files

| Output in `results/` | Unit |
|:---|:---|
| `baseline.csv`, `rules.csv` | Study by import mode, then check; includes all skip reasons. Blank missing-core fields mean none missing. |
| `challenges.csv` | Eligible study by perturbation; count one target per subject. |
| `sample_stress.csv`, `thresholds.csv` | Study by DV multiplier, sample position or cutoff. Do not add first samples to all samples. |
| `coverage.csv` | Study-level positive observations, comparison group size and assessed first targets. |
| `controls.csv` | Study by paired transformation. A changed outcome is a change in status, count or linked evidence. |
| `co_dose_reference.csv`, `co_dose_attribution.csv`, `split_drug.csv` | Drug-specific mismatches, counterfactual group size and separate drug runs. |
| `analyte_mapping.csv`, `duplicates.csv` | Combination study metadata probe and duplicate-key audit. |
| `timing.csv`, `dv_scale.csv`, `dose_levels.csv` | Nimotuzumab timing, assumed DV transformation and dose-level probes. |
| `replication.csv` | Overlap with the R remifentanil and theophylline distributions; not new cohorts. |
| `environment.csv` | Engine, code hash, R and selected dependency versions. |

In `comparison/`, files with the same names describe the revised engine.
`common_checks.csv` compares the original 38 checks on mapped PK inputs;
`review_inputs.csv` separates endpoint selection from as-read performance
and records unmodified concentration alert counts. `targeted_probes.csv`
audits TAD and optional reference dose matching. `paired_samples.csv`
contains the version-specific, common default and three-way common target
sets, respectively. `review_tradeoffs.csv` reports *additional* medium
hits at 4, not total detections. Join on study and challenge and add
`new_high` to obtain combined detections. Subject percentages must be weighted by subject
counts across studies, never added. Candidate results do not replace
the historic estimates in `results/`.

Regenerating HTML does not rewrite the scientific interpretation. Keep these studies out of any future untouched test set.
