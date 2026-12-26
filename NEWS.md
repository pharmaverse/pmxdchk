# pmxdchk 0.0.0.9000

## Checks

* Dosing histories, predose comparisons and plots now respect a shared
  `DRUGID` or multiple matching dose/sample compartments. Ambiguous
  combinations are not normalized to an arbitrary simultaneous dose.
  CORE-OBS-005 reports sample coverage, reference amounts and group sizes.
* CORE-TIME-005 compares supplied `TAD` with elapsed time since the
  applicable dose start. CORE-DOSE-008 compares paired positive `AMT` and
  `PLANAMT` in the same units. CORE-OBS-007 offers an optional, separate
  concentration review band (`review_nmad`). It is off by default and
  does not change the primary outlier cutoff.
* CORE-STRUCT-005 retains auxiliary duplicate events, with medium priority
  for identical non-observation grid events apart from record numbers.
  Duplicated samples, doses and conflicting records remain high priority.
* The app and `run_nmpk_checks()` accept more PK aliases, explicit
  `pk_ytype` selection and an optional `dv_scale` transformation. Separate
  AMT and DV records can support EVID derivation. Missing source fields
  remain flagged. Exports and report markers retain source row numbers.
* The benchmark adds 18 synthetic review cases based on six external
  datasets. Tests now check the dose reference, group sizes, reconstructed
  TAD and review priority in addition to the affected records.

* CORE-DOSE-003, CORE-DOSE-004 and CORE-OBS-006 keep subject IDs
  separate by study. A dose or sample in one study no longer covers a
  missing record in a different study with the same ID. Blank study
  labels can follow the sole known study of an ID in coverage and timing
  checks without altering the supplied records.
* CORE-OBS-002 skips when no observed DV can be compared with a finite
  LLOQ. Factor limits are read as their labels, not their storage codes.
* The app rejects header-only files. For a dataset with zero rows,
  `run_nmpk_checks()` returns skips and the report states that no checks
  were completed.
* CORE-DOSE-007 recognizes SS 2 and 3 and checks the dose event and
  interdose interval. Steady-state constant input is distinguished from
  an inadvertent zero dose. Model compatibility still needs review.
* CORE-OBS-001 checks MDV codes including 100 and 101. A BLQ or censored
  placeholder is no longer counted as a quantified sample. A missing
  sample cannot bracket a mid-profile BLQ. CORE-CMP-003 no longer depends
  on an analyte label or a completed concentration outlier check.
* Checks and profiles share the dosing timeline, including resets, tied
  events in input order and ADDL/II schedules with intervening doses.
  Duplicate, timing and minimum sample checks recognize PERIOD. A check
  requiring TIME skips when no usable times are available.
* CORE-INT-003 compares positive dose-normalized concentrations at shared
  sampling times, with one vote per subject and a minimum group size.
  Blank study identifiers no longer create an extra study.
* Every check now carries a plain-language rule and guidance on what to do when
  it flags; `check_catalogue()` lists them and the app shows them next to each
  finding.
* `run_nmpk_checks()` returns a `title` column, and partial `thresholds` lists
  fall back to `default_thresholds()`. New thresholds: `outlier_iqr_k` and
  `predose_cmax_frac`.
* New findings: DV or MDV = 0 on dose records (CORE-OBS-001), DV below LLOQ
  without a BLQ flag (CORE-OBS-002), non-numeric `ID` (CORE-STRUCT-002), missing
  `EVID` (CORE-STRUCT-003), `ID` versus `USUBJID` uniqueness (CORE-INT-001),
  exclusion reason on a record that is not excluded (CORE-MR-001), `ADDL` on
  non-dose records (CORE-DOSE-005), and placeholder `RATE` values or
  `AMT` / `RATE` / `DUR` disagreement (CORE-DOSE-006).
* Fewer false positives: outliers are compared within nominal time point and
  analyte (CORE-OBS-005, CORE-TIME-004), BLQ troughs before the next dose are
  not "mid-profile" (CORE-OBS-003), ordinary dose levels are not outliers
  (CORE-DOSE-002), `TIME` may restart on reset records (CORE-TIME-001), and
  time-varying covariates are no longer reported as inconsistent fixed
  covariates (CORE-COV-001, CORE-COV-006).
* Changed rules: predose concentrations are compared with 5% of the subject's
  Cmax (CORE-OBS-004); covariate outliers use boxplot fences and cover more
  covariates (CORE-COV-004); missingness is reported by event type and flags
  only unexpected gaps (CORE-STRUCT-006); duplicates are split into exact rows
  and conflicting values (CORE-STRUCT-005); cross-study medians are compared
  from two studies upwards (CORE-INT-003); CORE-MR-003 lists the subjects
  flagged by other checks.
* `USUBJID` and `VISIT` are canonical variables; `USUBJID` is no longer preferred
  over a numeric identifier for `ID`.
* `run_nmpk_checks()` stops with an error on an unknown threshold name or a
  threshold that is not a single non-negative number, instead of running the
  checks with it.
* Mapping a column to a canonical name that another column already carries no
  longer fails; the other column is kept as `<name>_original`.
* The study type no longer decides which checks run. Every check runs on
  every dataset and skips itself, with the reason, when the variables it
  needs are absent. `run_nmpk_checks()` loses its `study_type` argument; the
  inferred types are returned in the `"study_type"` attribute as a
  description. `check_catalogue()` has a `needs` column in place of
  `study_types`.
* New `write_check_report()` writes the findings to a single HTML file: key
  figures and the outcome of the checks, the concentration-time profiles of
  all subjects with the flagged observations marked, the checks to review,
  the rule, guidance, subject profiles, and affected records of each one,
  and the run information. It needs no pandoc or LaTeX; print the file from
  a browser to get a PDF.
* The findings of `run_nmpk_checks()` carry what a report needs, as
  attributes: the dataset as it was checked and as it was given, its
  mapping and name (new `dataset` argument), the thresholds, and the time
  of the run.
* The dataset is prepared once, before any check: the mapping is applied
  and `TIME`, `NTIME`, `EVID`, `MDV`, `DV`, `AMT`, `RATE`, `DUR`, `II`,
  `ADDL`, and `SS` are converted to numbers. CORE-STRUCT-002 also reports
  values of `NTIME`, `DUR`, and `SS` that are not numbers.
* The four entries that describe the dataset and never flag (study type,
  record counts, imputation flags, flagged subjects) are summaries: their
  status is `info`, not `pass`, they run after the checks, and
  `check_catalogue()` marks them in a `kind` column. That leaves 38 checks.
* Five cutoffs that were fixed in the code are thresholds:
  `outlier_min_n` (5), `cov_change_frac` (0.5), `rate_dur_tolerance`
  (0.05), `study_median_fold` (2), and `analyte_magnitude_fold` (1000).
* The columns some checks need are part of the variable mapping, where
  they were found by name patterns that could not be seen or corrected:
  `BLQ` (BLQ or censoring flag), `LLOQ`, `EXCL` and `EXCLRSN` (exclusion
  flag and reason), and `ANALYTE`. `guess_mapping()` proposes them.
* `run_nmpk_checks()` guesses the mapping when none is given, so a dataset
  with CDISC ADPPK names can be checked without one; pass `character()` to
  use the column names exactly as they are.
* The covariates of a dataset can be stated: new `covariates` argument of
  `run_nmpk_checks()` with `continuous`, `categorical`, and `time_varying`
  names. New `guess_covariates()` returns what is assumed otherwise, and the
  findings and the run information record what was used.
* `write_check_report()` takes the decisions made for single subjects in
  `subject_triage`.
* `guess_mapping()` is exported: it proposes the mapping from CDISC ADPPK and
  other common column names to the NONMEM names, as the app does.
* Findings have a `unit` column that states what `n_flagged` counts (records,
  subjects, variables, values, ...).
* New check CORE-STRUCT-008: flags a subject whose records are not contiguous
  in the dataset, which NONMEM reads as several individuals.
* Study type inference ignores dosing variables that carry no value: `ADDL`,
  `II`, `SS`, `RATE`, and `DUR` count only with a non-missing value other than
  zero, and `OCC`, `DOSNO`, and `PERIOD` only with more than one value. A
  single-dose dataset with empty dosing columns is no longer inferred as
  multiple dose and IV.
* CORE-OBS-005 divides each concentration by the amount of the subject's most
  recent dose before comparing, so a cohort is no longer flagged for its dose
  level. Observations of subjects without a dose record are not assessed; the
  flagged records carry a `dose_normalized_dv` column.
* CORE-COV-004 and CORE-COV-006 assess laboratory covariates (creatinine,
  CrCL, eGFR, albumin, ALT, AST, bilirubin) on the log scale, where their
  skewed distributions no longer produce outliers, and flag a value of zero or
  below.
* CORE-MR-001 reads the exclusion reason only from a variable named for it; an
  unrelated variable such as `DCSREASON` no longer flags every record.
* A record with a missing `EVID` is no longer reported as a subject without a
  dose (CORE-DOSE-003), and CORE-TIME-003 no longer warns when `VISIT` is
  mapped without `ID`.
* The checks run in less than half the time on a large dataset (16 s instead
  of 37 s on 211,000 records); the results are the same.
* CORE-STUDYTYPE-001 is titled "Study Type Inference": the study type is no
  longer confirmed by the user.
* Fewer flags on features of a study, found by running the checks on public
  datasets of real studies (quinidine, phenobarbital, warfarin, mavoglurant):
  a loading dose is compared with other first doses, not with maintenance
  doses (CORE-DOSE-002); a covariate is time-varying when it changes in more
  than one subject in ten, instead of half of them (CORE-COV-001,
  `guess_covariates()`); sparse sampling in more than one subject in ten is
  the design of the study, not a shortage of records (CORE-OBS-006); and two
  doses at the same time in different occasions are not a repeated dose
  (CORE-TIME-002).
* CORE-OBS-005 without a nominal time compares concentrations at a similar
  time after the latest dose, instead of all concentrations of an analyte
  with one another, which flagged trough samples. Without a usable dose
  record it compares concentrations at a similar `TIME`. It skips when no
  group of observations is large enough to assess.
* CORE-OCC-001 reports a `TIME` that starts again at a new occasion as that:
  one record for each restart that is not a reset record (`EVID` 3 or 4),
  instead of every record of the later occasion.
* A dataset without `MDV` is checked as one with `MDV` 0 on observation
  records and 1 on all others. CORE-STRUCT-001 still reports `MDV` as missing
  and says so; the checks that need it no longer skip.

## App

* Optional AI Review and Enhanced QC. `run_app()` remains rule-only by
  default. An explicit `assistant` can consume the `review_evidence()`
  aggregate summary. The separate pmxdchk.ai package provides an offline
  mock, optional model providers and human-approved study rules. The model
  workflow starts off and requires confirmation per request. The browser
  demo keeps its fixed examples, never calls a model and never loads the
  extension. No assistant changes core rule statuses or reviewer decisions.

* Completed, skipped and failed checks are counted separately. The app
  accepts a missing source MDV, explains the derivation from EVID and
  records it in the run information. The reference example is labelled
  as such because it can still prompt review.
* The Skipped view gives the reason for each skipped check. Next unreviewed
  skips decided findings and wraps to the first outstanding finding.
  On narrow screens, decisions appear below the check title.
* Re-runs invalidate a finding decision when the affected records, subjects
  or summary tables change. A retained subject override stays visible even
  when one subject remains. Empty review exports now include CSV headers.
* Built-in example datasets can be loaded from the Data tab.
* Uploads accept comma-, semicolon-, tab-, and space-delimited text and read
  `.`, the NONMEM null value, as missing.
* Column types of an uploaded file are decided from every value: a numeric
  column with a few text values is kept as text and reported by
  CORE-STRUCT-002, where those values were previously read as missing. Rows
  with a different number of fields than the header raise a warning.
* Files up to 500 MB can be uploaded (previously 5 MB); set
  `options(shiny.maxRequestSize = )` before `run_app()` for another limit.
* New Report tab: downloads the check report with the plots and the review
  decisions and comments, for the findings to review or for every check
  that ran.
* The step that confirmed the study type is gone: load, map, run. The
  inferred study type is shown on the Overview tab.
* The five new thresholds are under "More thresholds" in the settings.
* Summaries are listed apart from passed checks, and the status line counts
  checks only.
* The mapping step has a "Flags and labels" group (BLQ flag, LLOQ,
  exclusion flag and reason, analyte name) and a "Covariates" panel where
  the guessed continuous, categorical, and time-varying covariates can be
  corrected.
* A column that carries a NONMEM name but is mapped to "(none)" is no
  longer read as that variable.
* The covariates chosen on the Data tab are no longer reset when a variable
  mapping is changed.
* A mapping or covariate changed after it was confirmed is pointed out: the
  checks use the confirmed ones until "Update mapping" is pressed.
* Findings open on the first finding to review, and stay on the finding shown
  when the checks are run again. A finding with one subject no longer asks
  for a decision on that subject besides the decision on the finding.
* Profiles keep the subject shown when the list of subjects is narrowed or
  widened, instead of going back to the subject opened from a finding.
* A header written as `#ID`, so that NONMEM skips it, is recognized. Column
  names that were empty or repeated in the file are reported.
* The data preview no longer offers a CSV export, which held the first 500
  rows only.
* A subject of a finding can be given a decision of its own ("issue to fix"
  or "not an issue"); the others follow the decision on the finding. A
  check that flags fifteen records for two different reasons no longer
  takes a single decision. The decisions stay when the checks are run again
  as long as the check still flags the subject.
* New export "Decisions by subject": for every finding to review, each of
  its subjects with the decision that applies. The report lists the
  decisions made for single subjects.
* Checks do not run while a threshold is empty or negative.
* Running the checks again keeps the decision on every finding that did not
  change and the comment on every finding still to review; it cleared all of
  them before. Loading another dataset still starts afresh.
* The flagged records are exported as rows of the uploaded file, with its
  column names and a `dataset_row` number, where the mapped names were used.
* Two new exports: the subject and summary tables of the findings, which no
  export contained, and the run information (dataset, time, package version,
  study type, thresholds, and variable mapping).
* Findings show what was counted ("3 subjects", "2 variables") in place of
  "flagged".
* The data preview searches the selected column or all columns across
  the whole dataset, not only its first 500 rows. A new dataset clears
  the preview filter.
* Findings is the main workspace: it lists the checks to review with triage
  progress, and for the selected check shows the rule, guidance, the profile of
  each affected subject, all result tables, and the triage decision, which is
  saved as it is entered.
* Overview describes the dataset before any check runs: all concentration-time
  profiles (by dataset time or time after the last dose), dose levels, and
  missing values by event type.
* The sidebar is replaced by a status line with the dataset, the state of the
  last run, and a run button; thresholds moved to the Data tab.
* Profiles can be filtered by check; new Check library tab.
* Results are cleared when another dataset is confirmed; a column can no longer
  be mapped to two variables.
* New compact, neutral theme. The Data tab shows the three steps next to the
  data preview; the status line stays visible while scrolling; the Findings tab
  shows the number of checks to review; severity, result, and triage state are
  shown as badges; plots use a colour-blind safe palette.
* "Next unreviewed" keeps the finding it opens in view; a tab opens at
  its top, also after "Run checks" at the bottom of the Data tab; going back
  from "All" to "Findings" opens the first finding instead of an empty pane.
* A threshold below its minimum, such as an outlier cutoff of 0, is refused by
  the app and by `run_nmpk_checks()` and named in the message. It was accepted
  and flagged nearly every observation.
* The check library shows no severity for a summary; counts use a thousands
  separator on every tab; the button on the Data tab reads "Re-run checks"
  after a run.
* Choosing a subject of a finding without a profile shows what the check
  found for that subject; the choice changed nothing on the page. A finding
  with one subject has no "Previous" and "Next" and, without a profile, no
  subject to choose.
* A flagged dose record is drawn as a red dashed line in the profile of a
  subject, as in the report.
* Very small numbers in the tables are written like 1.0556e-5 instead of
  0.000010556.
* `run_app()` raises the upload size limit while the app runs and unsets it
  when the app stops; the option stayed set for the rest of the session.

## Documentation

* New vignette, "Get started with pmxdchk": the checks from a script, step by
  step.
* The package has a website, <https://pharmaverse.github.io/pmxdchk/>, with the
  function reference and a check reference built from the package. The browser
  demo moved to <https://pharmaverse.github.io/pmxdchk/demo/>.
* New website section, "Benchmark": one page for each constructed case the
  checks are held to (errors that must be flagged and study designs that must
  not), with the result of the current package, a profile, the records, and a
  review form. A review is published as a GitHub discussion, and a case
  passes when two reviewers approve it and nobody disagrees. Every check of
  the checklist now has a case that it must flag and a case that it must
  pass. The suite includes 97 constructed cases and two real datasets.
  New cases distinguish incomplete clocks, tied doses, scheduled repeats,
  study and period boundaries, and repeated assays at the sample-size cutoff.
* Review drafts are now versioned. Opening a GitHub draft no longer marks
  a case as reviewed. The queue prioritizes reworked cases for returning
  reviewers and cases that need a second opinion.
  The website and tests share a scorer that distinguishes flags, passes,
  expected skips and execution errors. For each expected flag in a constructed
  case, it also verifies the affected rows, subject IDs or summary targets.
  Case pages count distinct IDs, which may differ from the subject count
  in pooled studies. Wide benchmark tables scroll within their sections.
  The SS superposition and cross-study concentration cases now match
  expectations.
  A case page lists its published reviews. A case that is reworked gets a new
  version: its earlier reviews no longer count, and the review queue offers
  it to its earlier reviewers first.
  The pages read the reviews in the browser, from a file that a small
  workflow saves when a review is published, so a review shows within
  minutes and the website is not built again for it.
* The report and the CSV exports can be downloaded in the browser demo; in
  Chrome and Edge the download failed with "File wasn't available on site".
* Help pages render code and links; they showed the markdown source.
