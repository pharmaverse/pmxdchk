# Study rule review

These 31 named templates cover specific assertions in 24 Enhanced checklist
IDs. They do not implement every possible interpretation of a protocol,
data specification or SAP. No free-form formula or R expression is accepted.
There is no automatic determination of compliance or protocol deviation.

## PK timing facts

```r
text <- c("PK sampling after the dose", "PK draw at 2 h (+/- 0.5 h)")
batch <- pmxdchk.ai::extract_study_facts(text)
batch$facts
batch$review
batch$proposals

# Example only: after checking the source, scope and clock.
approved <- pmxdchk.ai::confirm_study_rules(
  batch$proposals, 1, "example reviewer", batch$document
)
# For live extraction, inspect text first and authorize each request:
# batch <- pmxdchk.ai::extract_study_facts(text, provider, confirm = TRUE)
```

The default is a limited English text parser in R. A provider with
`documents = TRUE` can instead select timing facts. It returns event,
original line number, time, nominal unit and absolute offset, never code,
filters or final rule parameters. R matches the event and numbers to
printed expressions, restores same-scale unit spellings, and records the
source line, offset unit and literal clock or day cues. A model's proposed
time, unit and offset are shown separately when present. A source quote
is the original extracted line, not a reconstruction of the PDF layout.

- A PK draw needs a symmetric window. An IV duration needs an explicit
  symmetric tolerance to become a proposal. A missing tolerance stays
  unresolved even if the model uses zero. Mixed units, conflicting facts,
  conditional language and unsupported ranges can hold an entire batch.
  Invalid response structure or nonexistent line references reject the
  request. There is no automatic replacement request.
- A held fact is not selectable. Read the surrounding paragraphs, schedule
  headers, amendments and footnotes, not just the cited line. Lexical
  screens can miss exceptions and cannot infer treatment, clock origin
  or applicable population. In particular, time from the end of infusion
  may not be measured on the analysis TIME axis. Do not approve an
  unscoped rule across visits or cohorts with different schedules.
- In Shiny, **Find in document** on longer documents locates matching
  lines locally. Inspect or adjust the selection before sending. Filter
  and grouping fields are applied locally only to timing proposals, not
  manual additions. The filter applies to every timing proposal; grouping
  applies only to samples. Use separate excerpts or manual rules for
  different scopes. Changing selection or units requires renewed timing
  confirmation. Search terms and scope fields are not request parameters.

## Structured dictionaries

```r
variables <- data.frame(
  Dataset = "ADPPK", Variable = c("ID", "ARM"),
  Type = c("num", "text"), Length = c(8, 10), Order = 1:2
)
datasets <- data.frame(Dataset = "ADPPK", KeyVariables = "ID, ARM")
spec <- pmxdchk.ai::parse_data_spec(variables, datasets = datasets)
spec$proposals
spec$review
# For a workbook containing several datasets, inspect the names first:
# pmxdchk.ai::parse_data_spec("study.xlsx")$datasets
# spec <- pmxdchk.ai::parse_data_spec("study.xlsx", "ADPPK")
```

Use a variables data frame, a CSV/TSV table or a workbook with Variables
and optionally Datasets. Headers are case insensitive. Name the variable
column Variable or Variable Name. Type/Data Type, Length and Order/Position
are recognized. Use Dataset for multi-table specs and Key Variables for
comma- or semicolon-separated keys in Datasets. Select one dataset before
review. Each input table is limited to 50,000 rows and a selected dictionary
to 500 variables. The normalized metadata citation includes only recognized
columns and imported row locations. It is not the full original workbook.

Type, position, length and key assertions generated here apply to the
**raw input**, before canonical remapping. Confirm that the selected spec
describes this input, not a different source domain. Numeric storage includes
integer and floating-point storage and numeric dates, not factors. Character
limits are checked on text, not SAS byte widths. Numeric widths are ignored.
Order must be a complete permutation starting at one. Missing key members,
duplicate fields, invalid metadata and conflicting declarations require
review. A rule for a field absent from the analysis data can be skipped;
absence is not a pass. These checks do not interpret Mandatory, value-level
metadata, codelists, labels or narrative derivations. Review such requirements
separately. There is no implicit model request, including on import failure.

## General rules in R

```r
library(pmxdchk.ai)
f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
path <- system.file("examples", "study.txt", package = "pmxdchk.ai")
doc <- read_study_document(path)
excerpt <- doc[1:9, ]
p <- extract_study_rules(excerpt, ai_mock())
p[, c("line", "kind", "field", "values", "unit", "where", "group", "quote")]
attr(p, "unresolved")

# Example selection only. Verify the quoted requirement and every parameter.
approved <- confirm_study_rules(p, c(1, 5), "example reviewer", excerpt)
result <- run_enhanced_checks(f, approved, units = c(AMT = "mg"))
result[, 1:9]
attr(result, "details")
```

A manual proposal needs the same confirmation:

```r
text <- "In arm A the dose is 50 or 100 mg."
draft <- propose_study_rule(text, 1, "dose", "50;100", unit = "mg", where = "ARM=A")
```

For a model, use an authorized provider with `documents = TRUE` and
`extract_study_rules(excerpt, provider, confirm = TRUE)`. Inspect the data
**before** calling. The model receives only the selected lines, numbers,
controlled vocabulary and instructions. It may miss exceptions or assign
an incorrect numeric target despite a verbatim quote. Select no rule until
you verify the quote in context, amendments, units, time origin, treatment
arm, occasion, exclusions, limits and study population. Discard a bad
proposal; add a corrected manual rule. Never consider an uncited line
reviewed just because the model skipped it. A cited line can still contain
other requirements. Approval is a local record, not an electronic signature.

## Local inputs and terms

- For `read_study_document()`, TXT, Markdown, CSV and TSV are UTF-8
  lines, not a reconstructed table. Use `parse_data_spec()` for dictionaries.
  PDF: text layer via pdftools. DOCX: body paragraphs via xml2, excluding
  diagrams, headers and footnotes. XLSX: one sheet via readxl, text cells
  joined per imported row; row numbering may exclude leading blank rows.
  No OCR, formula recalculation or automatic unit conversion. Compare with
  the source where wrapping, page breaks or merged cells affect interpretation.
- Local document cap: 10 MB and 5 MB extracted text; Shiny upload limits may
  be lower. Select at most 300 lines and 20,000 characters. A model can
  propose at most 50 rules per excerpt. The general rule mock only reads lines of the form
  `QC | kind | field | values | unit | where | group | tolerance`. Use
  plain ASCII field names, semicolon lists and a single value per condition.
- Fields use mapped names except raw metadata checks. `where` is exact
  equality joined by AND, e.g. `ARM=A;PERIOD=1`. No OR, ranges or code.
  Empty means the whole input. Filters restrict **target** records. Previous
  measurements or a reference dose may be outside that filter. Review
  group membership for pooled IDs and use `ID;STUDYID;PERIOD` as appropriate.
  The engine adds ID to subject rules, not to uniqueness keys.
- Supply verified units separately by field, e.g. `TIME=h;AMT=mg;DUR=h`.
  Labels must match exactly. For time rules, confirm the same scale and
  origin across relevant variables. Tolerance is absolute where numeric
  comparisons apply; change uses a fractional tolerance. Ignore neither
  reset events nor ambiguous keys. Resolve core data errors first.

## Templates

Use `study_rule_catalogue()` for check IDs and default fields. Dose events
are EVID 1 or 4. Quantitative samples require EVID 0, supplied MDV 0, finite
DV and no positive mapped BLQ flag. The analysis must contain all necessary
strata. No rule can discover a subject absent from all input tables.

| Kind | Values and scope |
| --- | --- |
| study_type | Required subset of the types inferred by the core; not a determination of the actual design. |
| steady_state | Allowed SS codes on selected dose rows. The core assesses SS and II consistency. |
| occasion, design | Allowed OCC, PERIOD, arm or design labels. Not sequence reconstruction. |
| period_time | Inclusive lower;upper TIME within the selected period. |
| min_samples | Minimum quantified samples per selected group. Select the intended population, occasion and analyte. |
| change | Maximum fractional change;maximum TIME gap between successive finite measurements. A zero baseline requires review. |
| concentration | Inclusive lower;upper DV, for quantified samples only. Use analyte-specific filters. |
| assay_limit | Allowed LLOQ values on selected observations. |
| required | Nonmissing field, no values. A missing column is flagged as one variable. |
| type, length, position | Raw R type; maximum character count; or one-based raw column position, respectively. |
| metadata | Raw label or format.sas;expected text. Missing attributes require review. |
| codes, unit_code | Allowed values or unit labels for one field. No conversion. |
| key | Unique, complete key fields in group, no values. Flags all rows of a duplicated key. |
| dose | Allowed AMT values; specify approved adjustments explicitly. |
| interval | Expected interval on a common TIME axis, including ADDL/II repeats. Resets start a new sequence. |
| duration | Expected DUR and/or AMT divided by positive RATE. Supplying DUR units attests that the quotient has the same unit. |
| sample_window | Nominal NTIME;early;late offsets around that nominal value in TIME. No sample at that NTIME in a selected group requires review. |
| predose | Minimum;maximum lead before the next explicit dose in input order. A filter is mandatory. An intervening reset or an earlier dose with additional repeats requires review. |
| washout | Minimum common-axis TIME gap from the preceding period's last scheduled dose to the next period's first dose. Group across periods. |
| blq | Allowed censored values including NA, or HALF_LLOQ alone. Verify DV and LLOQ use the same units. |
| exclusion, imputation, compartment | Expected MDV, imputed field, CMT or DVID values on selected rows. No implicit exclusion policy. |
| eligibility | Inclusive lower;upper bounds on a numeric variable. Select the intended assessment, not every visit by accident. |
| baseline | Separate measurement field;lower;upper TIME. Compare to last finite measurement in the window. |
| locf | Separate measurement field;maximum age. Compare to last finite measurement at or before target TIME. Conflicting ties require review. |
| source_match | Source field as values; analysis=source key pairs as group. Only one-to-one matches. |

## Local reconciliation

Supply a **preselected source subset** with a complete natural key.
The Shiny input is CSV (read as text) or XPT (optional haven package).
The source table is never sent for document extraction.
In R, pass a data frame as `source`. Example: field `AMT`, values `EXDOSE`,
group `ID=SUBJID;SEQ=EXSEQ`. Harmonize units and key formatting first.
Compare literal text by default, or use positive tolerance for numeric
matching. Unmatched keys on either side flag. Missing or duplicate keys
and indeterminate values require review. This is not a many-to-many join,
visit-window matching or automatic ADaM/SDTM lineage reconstruction.

## Interpretation and export

- **pass**: tested assertions agree; **flag**: at least one discrepancy;
  **review**: insufficient or ambiguous evidence; **skip**: no applicable
  comparison or unavailable inputs. An enhanced status never rewrites core QC.
- `n_assessed` excludes unresolved comparisons. A flag may coexist with a
  positive `n_review`. A blocked rule may need review with zero assessed
  records. Read the reason and both counts.
- Rules CSV includes the normalized assertion, citation, excerpt fingerprint,
  origin, reviewer and UTC approval. Exceptions CSV uses rule IDs and
  1-based analysis/source row numbers. For a group, the row is an anchor,
  not an invented missing sample. Save both alongside the exact input version.
  A checksum catches accidental changes; there is no persistent audit server.
  Results reset after input changes. Exports can be confidential.
