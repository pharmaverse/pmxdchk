# pmxdchk.ai

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

Optional review and study-specific quality checks for `pmxdchk`. The core
package does not import this package. Installing it enables nothing.
The offline mock uses R templates; it is not a language model.
Live models suggest explanations, verification steps and data queries.
Neither a model nor a document can execute code or approve its own rules.

## Install locally

Use a fresh R session at the repository root. Install both packages from
the same revision, in order:

```r
# install.packages("pak")
pak::local_install(".", upgrade = FALSE)
pak::local_install("extensions/pmxdchk.ai", upgrade = FALSE)
# Optional readers for PDF, DOCX, XLSX and source XPT respectively:
# install.packages(c("pdftools", "xml2", "readxl", "haven"))
pmxdchk::run_app(assistant = pmxdchk.ai::ai_mock())
```

For an offline trial, switch on review in **Data**, use **Example with
issues**, confirm mapping and run the checks. Select a flagged finding or
open **Enhanced QC**. No credentials are needed. The root package archive
excludes the entire `extensions/` directory.

## Review a finding

```r
f <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
p <- pmxdchk.ai::ai_mock()
id <- "CORE-DOSE-001"

pmxdchk.ai::build_ai_evidence(f, id)
pmxdchk.ai::ai_review(f, p, id)
pmxdchk.ai::ai_review(f, p, id, task = "related")
pmxdchk.ai::ai_review(f, p, id, task = "draft_query")
pmxdchk.ai::ai_review(f, p, task = "review_summary")
```

The evidence uses the unit of the check: a variable count is not a subject
count. Related flags count distinct shared flagged rows and nonblank ID
values. An ID can refer to more than one subject in pooled data. Overlap
does not establish causality. A missing link does not rule one out.
The run summary counts pass, flag, skip and error separately, excluding
descriptive summaries.

## Shiny modes

| Launch | Availability | Review |
| --- | --- | --- |
| `pmxdchk::run_app()` | None | Standard rule-based workflow |
| `pmxdchk::run_app(assistant = pmxdchk.ai::ai_mock())` | Switch on in Data, then request a review of a flag | Offline template using summary counts |
| `pmxdchk::run_app(assistant = provider)` | Switch on in Data, inspect the destination and request, confirm each send | Optional model, bounded by the deployment settings |
| Shinylive build | Example with issues, default mapping, covariates and thresholds only | Fixed teaching example; uploads never qualify |

Drafts are session-local. Switching findings, disabling review, changing
the data or settings, or re-running checks clears an open draft. Only
**Append query to comment** adds text to the ordinary editable comment,
with a source label. That comment then follows the usual CSV and report
rules. No draft sets a decision, including per-subject decisions.

## Configure one approved model

The app owner configures trusted R code on the server. Do not accept a
credential, provider or endpoint from a browser, uploaded file or model.
Use a model that supports the specified JSON mode. These constructors do
not contact the service. Replace all model names with approved local values.

```r
# Ollama: native local /api/chat, with an already installed model
provider <- pmxdchk.ai::ai_ollama("local-model")
# OpenAI: OPENAI_API_KEY
# provider <- pmxdchk.ai::ai_openai("your-model")
# Azure: AZURE_OPENAI_ENDPOINT (origin), AZURE_OPENAI_API_KEY
# provider <- pmxdchk.ai::ai_azure("your-deployment")
# Compatible service: full HTTPS URL, JSON object mode by default
# provider <- pmxdchk.ai::ai_custom(
#   "model", "https://your-approved-service.example/v1/chat/completions",
#   api_key = Sys.getenv("APPROVED_SERVICE_KEY"), strict = TRUE
# )
pmxdchk::run_app(assistant = provider)
```

OpenAI and Azure use chat completions with a strict schema. Azure uses
the v1 path and API key authentication. The compatible adapter can request
plain JSON or the strict schema. For model support, check the
[OpenAI structured output guide](https://platform.openai.com/docs/guides/structured-outputs),
[Azure API lifecycle](https://learn.microsoft.com/en-us/azure/ai-foundry/openai/api-version-lifecycle)
and [Ollama chat API](https://docs.ollama.com/api/chat).
No redirect, automatic provider switch or model installation is intended.
A loopback address is not a guarantee of offline execution. Verify the
service, network policy, data processing terms, logs and retention locally.
Do not serialize a configured provider: its credential is held in R memory.

### Evidence permissions

| Level | Deployment | Per-request payload |
| --- | --- | --- |
| L0 | No provider or app switch off | No model request |
| L1 | Default `max_scope = "summary"` | Catalogue metadata, flag count and unit, overlap counts and a fixed reason code when available. A run review uses status counts and each flag's ID, title, severity, count and unit. |
| L2 | `max_scope = "flagged"` | L1 plus at most 10 flagged rows, no times |
| L3 | `max_scope = "subject"` | L1 plus at most 15 rows from one affected local ID. TIME and NTIME use a shared shifted origin. |

L2 and L3 use only available numeric EVID, AMT, RATE, DUR, ADDL, II, SS,
MDV, DV and LLOQ, plus a flagged-row indicator. No source identifiers,
row numbers, free text, file names, reviewer comments or covariates are
included. This is minimization, **not a guarantee of anonymity**.
Rare profiles and small counts can be identifying. L3 rejects IDs flagged
for cross-study reuse. Data stay within the R session until confirmation;
in a hosted Shiny deployment that session is on the server.

For a script, inspect `build_ai_evidence()` first. Use
`ai_review(f, provider, id, confirm = TRUE)` for one L1 call. Live
responses include `explanation`, `hypothesis`, `modeling_impact`,
`next_step`, `draft_query` and `evidence_ids`. The `related` task is local.
Run review requires `task = "review_summary"` without an ID. Invalid JSON,
unknown citations, refusals and connection errors do not alter findings.
For unambiguous SS, infusion and duplicate flags, the selected review
can include a predefined reason code. No issue text is forwarded. Drafts
must be human-directed requests; SQL-like queries, numbers and obvious
placeholders are rejected. In Shiny, a failed request offers a separate
local template that is never appended automatically. Schema checks cannot
establish that a narrative is scientifically correct.

## Enhanced QC

Use **Load locally** and review the detected input before selecting rules.

| Input | Default route |
| --- | --- |
| XLSX, CSV, TSV or pasted variable table | Local R dictionary parser. Select one dataset if several are declared. No model fallback. |
| Protocol text, PDF or DOCX | PK timing facts. Select a short excerpt and run locally, or inspect and authorize a model request. |
| Example or explicit `QC \|` lines | Existing template reader offline; select **Protocol: PK timing facts** to try the PK example. |
| Other prose or SAP | Choose **Other narrative or QC lines** explicitly. General model drafts do not receive the PK-specific numeric screen. Manual rules remain available. |

Check the citation, any unresolved lines and the scope of each assertion.
Use local filters and sample groups for treatment or occasion differences.
Verify units (example only: `AMT=mg;TIME=h;DUR=h`) and the time origin.
Enter a reviewer and confirm only checked rules. Filtering the candidate
list does not deselect hidden items. Study results and exceptions download
separately and may contain sensitive quotes, row numbers and reviewer names.

```r
timing <- pmxdchk.ai::extract_study_facts("PK draw 1 h (+/- 0.25 h)")
timing$facts
timing$review

vars <- data.frame(Variable = c("ID", "ARM"), Type = c("num", "text"),
                   Length = c(8, 10))
spec <- pmxdchk.ai::parse_data_spec(vars)
spec$proposals
# For a workbook: pmxdchk.ai::parse_data_spec("study.xlsx", dataset = "ADPPK")
```

Live document processing is **separate from the evidence ceiling**:
set `documents = TRUE` only if approved and confirm each selected excerpt.
The selected text may itself contain identifiers or confidential data.
Only its text and line numbers are used as document input, not a dataset,
source table or worksheet name. Review, redact and select locally first.
Read [study rules](STUDY_RULES.md) for formats, semantics and limitations.

## Benchmark

```r
b <- pmxdchk.ai::benchmark_assistant(documents = TRUE)
b$cases[, 1:10]
b$document
b$manual_review
```

See [benchmark protocol](BENCHMARK.md) for the live acceptance procedure
and reviewer rubric. The mock tests the workflow, not model quality.

## Development

From the repository root with the current main package installed:

```r
testthat::test_local("extensions/pmxdchk.ai")
```

Run `R CMD build extensions/pmxdchk.ai` and check the resulting archive
separately. The static demo is built with `Rscript dev/make_shinylive.R`
and never installs or sources this extension.
