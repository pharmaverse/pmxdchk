# pmxdchk

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/pharmaverse/pmxdchk/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pharmaverse/pmxdchk/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

## Overview

`pmxdchk` is an open-source R package (part of the [pharmaverse](https://pharmaverse.org/)) for checking the quality of NONMEM-style and ADPPK pharmacometric datasets before modeling. It provides:

- **38 data checks** covering dataset structure, time, dosing, observations, covariates, compartments, occasions, and pooled studies, and 4 summaries that describe the dataset. Each check states the rule it applies and what to do when it flags, and decides from the data whether it applies.
- **A Shiny app** to load a dataset, look at it, work through the findings with the affected records and subject profiles next to each one, record a decision per finding, and export the results.
- **A headless entry point**, `run_nmpk_checks()`, that runs the same checks from a script.

## Try it in your browser

**<https://pharmaverse.github.io/pmxdchk/demo/>**

No installation needed. The demo runs entirely in your browser (WebAssembly): data you load are not uploaded to any server. The first load takes about a minute. Click *Example with issues*, *Confirm mapping*, then *Run checks*.

## Benchmark

**<https://pharmaverse.github.io/pmxdchk/benchmark/>**

The cases the checks are held to: small constructed datasets, each about one situation, with the result that is expected. Half of them are errors that must be flagged; the other half are study designs that look like an error and must not be flagged. Each case has a page with the data, the expected result, and what the current package says.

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

1. **Data** — upload a delimited text file (`.csv`, `.txt`, `.dat`) or load a built-in example, confirm the variable mapping and the covariates, and run the checks. CDISC ADPPK names such as `USUBJIDN`, `AFRLT`, and `WTBL` are mapped to NONMEM names automatically, and so are the columns some checks need, such as the BLQ flag and the LLOQ.
2. **Overview** — counts, concentration-time profiles of all subjects, dose levels, and missing values.
3. **Findings** — the checks to review, most severe first. Each shows its rule, the affected records, the profile of each affected subject, and what to do. The decision on a finding applies to all its subjects unless a subject is given a decision of its own. Decisions stay in place when the checks are run again and the finding has not changed. Five CSV exports: the findings with decisions and comments, the decision that applies to each subject of each finding, the flagged records with the columns of the uploaded file, the subject and summary tables, and the run information (dataset, time, package version, study type, thresholds, mapping, covariates).
4. **Profiles** — any subject's profile and records, with flagged records marked.
5. **Report** — one HTML file with the key figures, the concentration-time profiles with the flagged observations marked, the findings with your decisions, and the detail of each finding with the profiles of its subjects. Print it from the browser to get a PDF.
6. **Check library** — every check and its rule.

The app runs locally: your data stay on your machine.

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
