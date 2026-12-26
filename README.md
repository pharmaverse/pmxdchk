# pmxdchk

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/pharmaverse/pmxdchk/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pharmaverse/pmxdchk/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

## Overview

`pmxdchk` is an open-source R package (part of the [pharmaverse](https://pharmaverse.org/)) for checking the quality of NONMEM-style and ADPPK pharmacometric datasets before modeling. It provides:

- **41 data checks** covering dataset structure, time, dosing, observations, covariates, compartments, occasions, and pooled studies, and 4 summaries that describe the dataset. Each check states the rule it applies and what to do when it flags, and decides from the data whether it applies.
- **A Shiny app** to load a dataset, look at it, work through the findings with the affected records and subject profiles next to each one, record a decision per finding, and export the results.
- **A headless entry point**, `run_nmpk_checks()`, that runs the same checks from a script.

## Try it in your browser

**<https://pharmaverse.github.io/pmxdchk/demo/>**

No installation needed. The demo runs entirely in your browser (WebAssembly): data you load are not uploaded to any server. The first load takes about a minute. Click *Example with issues*, *Confirm mapping*, then *Run checks*.

In *Findings*, *AI Review* shows a pre-generated example only for that built-in dataset with the original mapping, covariates and thresholds. Uploads run the usual checks without the example. No model, credentials or extension package are used by the demo.

## Benchmark

**<https://pharmaverse.github.io/pmxdchk/benchmark/>**

The benchmark pairs small constructed datasets with explicit expectations. Every check has a case it must flag and a case it must pass. A case matches only when the full set of flags, the watched checks' outcomes and the specified rows, subject IDs or summary targets agree. An execution error always fails the case. Two real datasets are reported separately. These results measure regression behavior, not clinical sensitivity or specificity.

The cases need the judgment of people who work with population PK data. [Review them here](https://pharmaverse.github.io/pmxdchk/benchmark/review/): three questions per case, about five minutes each.

## Installation

```r
# Install the development version from GitHub
# install.packages("pak")
pak::pak("pharmaverse/pmxdchk")
```

## Usage

### In the app

```r
library(pmxdchk)
run_app()
```

1. **Data**: upload a delimited text file (`.csv`, `.tsv`, `.txt`, `.dat`) or load an example. Confirm the proposed mappings, including ADPPK names such as `USUBJIDN`, `AFRLT`, and `WTBL`, and the covariates. If source `MDV` is absent, it is derived from `EVID` for checking. The missing source column is flagged and the derivation is recorded.
2. **Overview** — counts, concentration-time profiles of all subjects, dose levels, and missing values.
3. **Findings**: review flags and execution errors, most severe first. *Next unreviewed* moves to a finding without a decision. *Skipped* lists checks that could not run and the reason. A decision applies to all affected subjects unless a subject has its own decision. Re-running retains decisions on unchanged findings. Five CSV exports cover findings and comments, decisions by subject, flagged records with the original columns, subject and summary tables, and run information.
4. **Profiles** — any subject's profile and records, with flagged records marked.
5. **Report** — one HTML file with the key figures, the concentration-time profiles with the flagged observations marked, the findings with your decisions, and the detail of each finding with the profiles of its subjects. Print it from the browser to get a PDF.
6. **Check library** — every check and its rule.

When run on your machine with the default settings, checks and reports stay local.

### Interpreting PK inputs

* For mixed PK/PD tables, select the PK `YTYPE`. Without `EVID`, inference
  requires separate positive dose amounts and observed concentrations with
  the opposite field missing. Missing source columns are still flagged.
* For combination therapy, map `DRUGID` on both doses and observations
  when possible. Without it, check whether matching `CMT` values really
  identify products. A single depot may feed several observed compartments.
* Map `TAD` only for time since dose start in `TIME` units, and `PLANAMT`
  only for a paired reference amount in `AMT` units. Discrepancies are
  review prompts, not automatic corrections.
* DV is unchanged by default. Select natural log or log10 only when the
  scale is documented. The optional second concentration review cutoff
  is disabled by default; setting `review_nmad = 3` in `thresholds` adds
  medium-priority signals without changing the primary cutoff of 5.

### Optional review and study checks

`run_app()` and `run_nmpk_checks()` work without an assistant. The optional
`pmxdchk.ai` package adds an offline mock, model-assisted review and
separate checks against human-approved study rules. The public browser
demo does not load this package. To try the offline workflow:

```r
# From the repository root. Install pak first if needed.
pak::local_install(".", upgrade = FALSE)
pak::local_install("extensions/pmxdchk.ai", upgrade = FALSE)
pmxdchk::run_app(assistant = pmxdchk.ai::ai_mock())
```

On *Data*, switch on *Enable AI review*. On a flagged finding, inspect
*Evidence summary*, then choose *Review finding*. Only rule metadata and
aggregate counts are used. A draft stays separate from decisions and reports
unless you explicitly append it as an editable comment. In *Enhanced QC*,
load the example, extract the rules and verify selected rules, units
and reviewer before running them. Enhanced results have separate exports.

For a live provider the app owner must configure an approved endpoint
and the reviewer must confirm each request. Selected evidence or document
text then leaves the R process. There is no automatic model fallback.
See the [extension guide](https://github.com/pharmaverse/pmxdchk/tree/main/extensions/pmxdchk.ai)
for the script interface and data boundary.

### From a script

```r
library(pmxdchk)

# CDISC ADPPK names are mapped to NONMEM names, and the covariates are
# picked out, by a guess. Look at both and pass your own where they are wrong.
mapping <- guess_mapping(names(adppk_corrupted))

findings <- run_nmpk_checks(adppk_corrupted, mapping = mapping)
attr(findings, "dataset")$covariates
findings[findings$status == "flag", c("check_id", "severity", "message")]

# A report of the findings, with plots, as one HTML file
write_check_report(findings, "check_report.html")

# The rule and guidance of every check
check_catalogue()
```

Two example datasets are included: `adppk_example` (from [`pharmaverseadam`](https://pharmaverse.github.io/pharmaverseadam/)) and `adppk_corrupted`, the same data with known issues injected.

## Documentation

The package website is at **<https://pharmaverse.github.io/pmxdchk/>**:

- [Get started](https://pharmaverse.github.io/pmxdchk/articles/pmxdchk.html) — the checks from a script, step by step.
- [Check reference](https://pharmaverse.github.io/pmxdchk/articles/check-reference.html) — what each check flags and what to do about it, built from the package.
- [Benchmark](https://pharmaverse.github.io/pmxdchk/benchmark/) — the cases the checks are held to, errors and study designs that look like errors, each with a short [review](https://pharmaverse.github.io/pmxdchk/benchmark/review/) form.
- [Function reference](https://pharmaverse.github.io/pmxdchk/reference/) and [changes](https://pharmaverse.github.io/pmxdchk/news/).

## Not yet available

- Reading SAS transport (`.xpt`) files.
- Reconciliation against source ADaM / SDTM datasets (checklist items `CORE-SRC-*`).

## Development

```r
devtools::load_all()
devtools::test()
```

The package is a [golem](https://thinkr-open.github.io/golem/) application. Each check domain has a `R/checks_<domain>.R` file of pure functions with matching tests in `tests/testthat/`; each file also registers its checks, with their rule, guidance, and the variables they need. The thresholds are declared in `threshold_specs()`. The Shiny modules are in `R/mod_*.R`.

`dev/make_shinylive.R` builds a browser-only copy of the app (WebAssembly, no server) for static hosting. The `pkgdown` workflow builds the website and this demo and publishes both to GitHub Pages, the demo under `/demo/`.

## License

[Apache License 2.0](LICENSE.md)
