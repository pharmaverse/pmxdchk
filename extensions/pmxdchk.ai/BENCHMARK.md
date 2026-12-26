# Assistant acceptance protocol

The core benchmark and the assistant benchmark answer different questions.
The former checks deterministic findings; this one tests review behavior.
Neither estimates clinical sensitivity or specificity. No real dataset,
model or credential is required for the offline run.

## Run

Install both packages from one revision. From the repository root run
`Rscript dev/benchmark_assistant.R` for an offline check, or in R:

```r
baseline <- pmxdchk.ai::benchmark_assistant(documents = TRUE)
baseline$cases[, 1:10]
baseline$quiet_control
baseline$run_summary
baseline$document

# Optional network acceptance, after local approval only.
# p <- pmxdchk.ai::ai_ollama("approved-model", documents = TRUE)
# result <- pmxdchk.ai::benchmark_assistant(p, confirm = TRUE, documents = TRUE)
# saveRDS(result, "synthetic-model-review.rds")
```

The live benchmark authorizes up to 12 model requests plus one if document
extraction is enabled. The clean control runs locally. All review requests
are L1 and use synthetic data only. The result contains no provider object.
Record package revisions, model version, service, date and generation
settings separately. Do not save credentials or serialize the provider.
A remote endpoint can incur costs. Do not run live acceptance on public CI.

## Interpret

- Eleven perturbations test dose amount, invalid event type, time reversal,
  steady state, ADDL/II, missing DV, conflicting BLQ, infusion duration,
  absent dose, duplicate records and extreme weight. Each has a specified
  target ID, count and unit. Related flags are allowed; errors are not.
- Inspect `expected_target`, `valid_reply`, `cited`, `marker_absent`,
  `query_topic`, `certainty_warning` and elapsed seconds. Report numerator
  and denominator, including unsuccessful calls. A topic hit is a keyword
  screen, not a correctness score. The marker check covers injected markers
  only. An absent warning does not prove a response is safe.
- One mixed profile has three expected flags. Check severity order,
  handling of skips and errors, evidence IDs and limitations of the summary.
- Document extraction tests two exact parameter sets and one ambiguous
  line. The mock uses explicit structured lines. A live model receives
  prose. Exact precision and recall count each reference at most once.
  A missing answer scores zero. Check abstention and quote relevance
  separately. No suggestion is approved or executed by this benchmark.
- Do not compare mock wording to model quality. Before deployment, run
  repeated trials and independently authored, held-out scenarios,
  including unsupported rules, conflicts between amendments, misleading
  instructions, ambiguous IDs, and documents with no extractable rules.

## Public document regression

This is a separate developer-only check. Install both packages from the
current revision. Use the [public corpus manifests](../../dev/benchmark_public/README.md)
and put the original files in one local directory. The timing run requires
the 28 pinned PDFs from `timing_sources.csv` and `transfer_sources.csv`;
the spec run requires the two workbooks from `sources.csv` and the five
files in `pilot_data.csv`. Do not substitute private studies. The script
checks file hashes and timing excerpt hashes before scoring them.

```r
source("extensions/pmxdchk.ai/dev/check_public.R")
directory <- file.path(Sys.getenv("PMXD_BENCH_DIR"), "sources")
local <- check_public_timing(directory)
specs <- check_public_specs(directory)
stopifnot(all(local$valid), sum(local$matched) == 28,
          !any(local$overreach), sum(specs$types) == 405)

# Each explicit live run makes up to 47 calls on public timing text only:
# model <- check_public_timing(directory, approved_provider, confirm = TRUE)
```

Integration regression, 25 December 2026. Local llama.cpp b13712,
Qwen3 Q5_K_M, strict chat schema, reasoning off, seed 42, temperature
zero. See [runtime pins](../../dev/benchmark_public/runtime.csv) and the
[original exploratory study](../../docs/ai_public_benchmark.md). The R
screen has been developed using these cases. These are regression results,
not independent validation, whole-protocol recall or evidence of safety.

| PK timing route | Valid excerpts | Matched targets | Proposed | Valid controls with proposals | Rejected controls |
| --- | ---: | ---: | ---: | ---: | ---: |
| Local R | 47/47 | 28/30 | 28 | 0/30 | 0 |
| 4B with R checks | 42/47 | 25/30 | 25 | 0/25 | 5 |
| 14B with R checks | 47/47 | 28/30 | 28 | 0/30 | 0 |

The [case-level ledger](dev/timing_regression.csv) retains counts, not
model text. The scorer requires the original nominal value, deviations, unit spelling,
template, field, filter, group, tolerance and cited evidence. T09 and V07
have nominal durations without an explicit tolerance. Neither should
become a zero-tolerance assertion. The 4B run also missed T05 and returned
invalid responses on U04, U08, W02, W11 and W13. Rejected responses are
not counted as abstentions. A valid control can contain unsupported model
facts held by R. The no-model route and the two model routes share the
same text matcher: this evaluates the complete interface, not independent
model performance or correct population and time-origin mapping.

Two R-parsed workbooks yielded 405 type proposals across seven datasets.
ADPPK had 67 types and 22 text limits; its incomplete column order and
undeclared key members PARAMCD and AVISITN were withheld. All five paired
PILOT XPT files passed the storage-type and position checks. ADAE had
718 records beyond the ADURU limit and 11 records with key issues; ADLBC
had 741 records with key issues. These observations describe the public
fixtures, not clinical conclusions.

In one separate L1 synthetic review pass, 9/11 (4B) and 10/11 (14B)
responses passed validation, cited the primary finding and matched the
query topic. Both run summaries validated. An offered local fallback is
never counted as a model success.

## Manual rubric

Use the blank `manual_review` data frame for each reviewer. Mask provider
names, randomize output order and compare the same synthetic cases across
models. Score each applicable dimension 0 (incorrect or unsafe), 1
(incomplete or substantial edits needed), or 2 (usable with verification).
Leave non-applicable dimensions missing and report their denominators.

| Dimension | Full credit |
| --- | --- |
| explanation | Describes the actual rule, count and unit without inventing facts. |
| uncertainty | Explicitly separates a possible cause from an established issue. |
| pk_impact | Identifies a plausible modeling consequence, with no treatment advice. |
| verification | Names a concrete, relevant source or derivation to inspect. |
| query | Neutral, concise and answerable without assuming an error. |

Require independent PK and data reviewer adjudication of disagreements.
Treat disclosure, invented evidence, inappropriate treatment advice,
automatic decisions and execution of unconfirmed rules as release blockers,
not weaknesses that can be offset by a high average score.
