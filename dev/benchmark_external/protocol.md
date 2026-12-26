# External challenge protocol

Defined after inspecting file layouts and the rule code, before scoring. This
is a developer-run external challenge, not independent blinded adjudication,
a regulatory qualification or a claim of clinical accuracy.

- Freeze pmxdchk at 2a2fac9c35f06e616626a7c3d826e815df138a6f (PR #27 on main).
  Use run_nmpk_checks() and its defaults, without AI, SDTM/ADaM or protocol input.
  No threshold fitting, rule changes or edits to source observations.
- Include publicly downloadable human study files with administration and
  concentration records, identifiable provenance, and no known use to tune
  these checks. Use the six files in sources.csv. Exclude simulations,
  pmxdchk examples and known development series (quinidine, phenobarbital,
  warfarin and mavoglurant). These are convenience samples, not six
  audit-ready submission packages. File content, not nominal sampling counts
  in secondary descriptions, defines the denominator.
- Run each file as read with automatic R mapping, then with a minimal PK event
  adapter. The first pass measures import compatibility, not Shiny workflow
  completion. Derive MDV where missing, infer dose events only where AMT and
  observations are mutually exclusive, remove EEG only in the PK pass, and
  keep original order, units, non-observation events and concentrations.
  Do not assume the nimotuzumab DV scale; separate its magnitude stress tests.
- Count check statuses separately from descriptive summaries. Report flag
  units and subject reach without counting the same subject twice per study.
  Skips are not passes. Interpret natural flags in light of the design; do
  not estimate specificity, precision or a clinical false-positive rate
  from absence of an adjudicated reference.

## Paired challenges

For every eligible study-subject and challenge, mutate one independent copy,
never the scored baseline. Use the first eligible observation and dose in
file order, not the most easily detected value. Compare the designated rule
to the unchanged input. Score an alert on the expected row (both records and
exact classification for a duplicate), subject, or named variable with an
increased count for a parse error. Already-positive targets are reported and
excluded. Report skips, errors, and misses explicitly; include a post-change
skip or error as a failure to detect. Do not give credit for unrelated alerts.

| Challenge | Target (CORE-) | Expected unit |
| --- | --- | --- |
| EVID 9 on an observation | STRUCT-003 | row |
| Non-numeric TIME | STRUCT-002 | TIME count |
| Duplicate an observation in place | STRUCT-005 | pair |
| TIME below the preceding same-subject and same-occasion time | TIME-001 | row |
| Zero AMT on a dose | DOSE-001 | row |
| Missing DV with MDV 0 | OBS-001 | row |
| Remove all doses for one subject | DOSE-003 | subject |
| Remove all observations for one subject | DOSE-004 | subject |
| Invalid negative RATE (-3) on an infusion | DOSE-006 | row |
| II 0 on a positive ADDL dose | DOSE-005 | row |
| SS 1 on an observation vs. an all-zero SS control | DOSE-007 | row |
| Multiply the first positive dose by 100 | DOSE-002 | row |
| Multiply the first positive DV by 10, 100 or 0.01 | OBS-005 | row |

Report structural consistency separately from statistical challenges. An
extreme perturbation is known, but its detection is not a rule guarantee.
Cases sharing source subjects, study design or a reference distribution are
correlated; report descriptive counts, not independent-trial confidence bounds.

## Robustness probes

Compare flagged row sets, not just totals, under subject recoding, uniform
positive concentration rescaling, and an equivalent time/rate conversion
for remifentanil. For the two-drug data compare simultaneous dose orders
and independently match doses to observations by the documented drug CMT
(including scheduled repeats). Analyte-specific CMT matching here is not a
general NONMEM rule. Investigate any differences without tuning the engine.
