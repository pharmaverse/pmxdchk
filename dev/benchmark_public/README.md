# Public assistant benchmark

[Findings and interpretation](../../docs/ai_public_benchmark.md) | [PK timing](results/timing_routes.csv) | [General scores](results/panels.csv) | [Case labels](excerpts.csv)

This is a local, opt-in research driver. It does not run under the package's normal test entry point, install providers, publish anything, change the app, or run model-generated code. Use it only on the public corpus and built-in synthetic fixtures. No company documents or API subscription are needed.

## Inspect the snapshot

The checked-in results and code fingerprints describe the **original
exploratory run**, before the fact interface was integrated. The package
sources have since changed without a version bump. Running these drivers
against a newer checkout is a new experiment, not a reproduction of the
original model responses. For the integrated interface, use the separate
[public document regression](../../extensions/pmxdchk.ai/BENCHMARK.md#public-document-regression).

From the repository root, with R, jsonlite and testthat installed:

```sh
Rscript --vanilla dev/benchmark_public/test.R
```

Or in the R console, run `source("dev/benchmark_public/test.R")`. Without `PMXD_BENCH_DIR`, this tests the scorer and the checked-in snapshot and skips two local integration tests. Set that variable only for the locally cached source checks. `figure.R` uses ragg and grid to regenerate the two charts from the snapshot; set `PMXD_OUTPUT` to the directory containing the result CSVs to use a different run.

The app never loads the scripts in this directory. The official results used R 4.5.2, pmxdchk and pmxdchk.ai 0.0.0.9000 from the same local checkout, pdftools 3.9.1 with Poppler 26.01.0, readxl 1.4.5, haven 2.6.1, digest 0.6.39, vctrs 0.7.1, httr2 1.2.2, jsonlite 2.0.0, testthat 3.3.2 and a UTF-8 locale. [Code fingerprints](code_hashes.csv) identify source files even if the development versions have not changed. They are SHA-256 over UTF-8 text joined with LF and no trailing newline.

## Verify the public inputs

Install both packages from this checkout, as described in the [extension guide](../../extensions/pmxdchk.ai/README.md), plus the readers above, openssl, testthat and ragg. Make both libraries visible to child Rscript processes. The following PowerShell 7 example creates a fresh external workspace. Make sure `Rscript` is on PATH in both consoles. The only network operations in this step download [general](sources.csv), [timing](timing_sources.csv) and [transfer](transfer_sources.csv) documents and [Pilot 3 datasets](pilot_data.csv).

```powershell
$env:PMXD_BENCH_DIR = Join-Path $env:TEMP ("pmxdchk-bench-" + [guid]::NewGuid())
New-Item -ItemType Directory -Path $env:PMXD_BENCH_DIR
$env:PMXD_FETCH = "yes"
$env:PMXD_PASS = "validate"
Rscript --vanilla dev/benchmark_public/run.R
Remove-Item Env:PMXD_FETCH
Rscript --vanilla dev/benchmark_public/test.R
```

All file hashes must match. An old source file that no longer matches the manifest must not be silently substituted. The two oversize PDF cases deliberately test the existing rejection. Imported lines, source locations, selected pages and automatically retrieved excerpts must match their fingerprints. Different Poppler versions can change line breaks. Inspect any drift rather than simply regenerating the hashes. Poppler reported two bad annotation destinations during the reference import; all selected text checks were reproducible from a second download.

## Run the models

The reference run used an NVIDIA RTX 4090 with driver 610.88, [llama.cpp b13712](https://github.com/ggml-org/llama.cpp/releases/tag/b13712) CUDA 12.4 for Windows, [Qwen3-14B](https://huggingface.co/Qwen/Qwen3-14B-GGUF) and [Qwen3-4B](https://huggingface.co/Qwen/Qwen3-4B-GGUF), both Q5_K_M. [runtime.csv](runtime.csv) pins the two upstream model commits, two release archives, URLs and byte-level SHA-256 checksums. Weights total about 13.4 GB. They are not bundled. Review upstream licenses and verify each downloaded file before loading it.

In a dedicated console, point `$server` and `$weights` at your verified local executable and GGUF directory. Set the working directory to the checkout. Create an ephemeral local bearer token once in the external workspace, not in the repository. The launcher is intentionally foreground-only so the server can be terminated after each model.

```powershell
$work = $env:PMXD_BENCH_DIR
Rscript --vanilla -e 'writeLines(as.character(openssl::base64_encode(openssl::rand_bytes(32))), file.path(Sys.getenv("PMXD_BENCH_DIR"), "runs", "token.txt"))'
$env:PMXD_MODEL = "Qwen3-14B-Q5_K_M"
& $server -m (Join-Path $weights "$env:PMXD_MODEL.gguf") --host 127.0.0.1 --port 4912 -ngl 99 -c 12288 -np 1 -a $env:PMXD_MODEL --jinja --reasoning off --temp 0 --seed 42 --no-webui --no-slots --offline --api-key-file (Join-Path $work "runs/token.txt") -n 1800
```

In a second console, use the **same absolute** `PMXD_BENCH_DIR`, set the same model name and opt in. The model alias is checked before the suite starts. Both consoles must use the same token file. Do not expose the listener to the network.

```powershell
$env:PMXD_MODEL = "Qwen3-14B-Q5_K_M"
$env:PMXD_LIVE_LOCAL = "yes"
Rscript --vanilla dev/benchmark_public/suite.R
```

Stop the first server. Repeat the server command and suite with `Qwen3-4B-Q5_K_M` in both consoles. Do not regenerate the token or use a different workspace between models. Stop the second server, then run the following from the same checkout. The aggregate step uses only local sources and cached replies.

```powershell
Remove-Item Env:PMXD_LIVE_LOCAL
$env:PMXD_OUTPUT = Join-Path $env:PMXD_BENCH_DIR "results"
Rscript --vanilla dev/benchmark_public/summarize.R
Rscript --vanilla dev/benchmark_public/test.R
Rscript --vanilla dev/benchmark_public/figure.R
```

A full pair makes 1,052 local generation requests, including repeats and diagnostics. For one pass, call `run.R` directly with `PMXD_PASS`, `PMXD_PANEL` and a unique `PMXD_TAG`. For example, `facts`, `transfer` and `transfer4` run the final 23-request panel with the 4B model loaded. Use the combinations in [suite.R](suite.R); it orchestrates the individual passes used to create the snapshot, not their original chronological order. Passes refuse to overwrite live runs. Hardware, caching and decoding can change results even at temperature zero. New runs are not required to reproduce the same number of successful replies.

The scripts temporarily trace internal request construction and validation in a fresh R process. Only experimental passes replace instructions. The stock pass uses the installed package unchanged. The main path calls `benchmark_assistant()` and `extract_study_rules()`; the extra branch diagnostic and the fact interface use the same internal transport. Raw replies in the external workspace contain source fragments. Do not commit raw runs, tokens, binaries, local downloads, credentials or requests. Dispose of the temporary workspace when no longer needed.

## PK timing panels

- [Timing development](timing.csv) has nine target excerpts (T) and 15 review-only controls (U). [Transfer](transfer.csv) contains eight target excerpts (V) and 15 controls (W) from 14 other protocols. The latter was selected after fixing the fact interface, R screen and comparator. Both panels use manually selected text, not automated retrieval. Positive cases are scoped selections, not authority for a study-wide rule. The lines and labels are not independently adjudicated.
- [Timing anchors](timing_anchors.csv) and [transfer anchors](transfer_anchors.csv) identify each nominal number in target order. [score_timing.R](score_timing.R) counts strict parameter matches, then the correct line, then numbers in the verbatim quote (`supported`). [Complete](results/timing_cases.csv) means all supported with no extras. Only those responses enter [synthetic execution](results/timing_execution.csv). [Boundaries](results/timing_boundaries.csv) instead test all 30 reference assertions, independent of model output. A zero deviation without an explicit tolerance is a representation of the nominal value, not a recommendation to flag every deviation.
- [facts.R](facts.R) changes the schema, not just the prompt. The R adapter checks a limited set of facts against cited text and feeds the package validator. It does not reconstruct study scope, conditions, asymmetric tolerance or a time axis. A raw fact can pass even when the nominal and offset units differ. Never execute these experimental candidates directly.
- [timing_screen.R](timing_screen.R) compares a narrow R parser with strict facts, same-scale spelling restoration, and a further context and unit screen. These are different treatments of the **same** responses. No values are converted. [Per-case counts](results/timing_replay.csv) use the suffix `_n` for total proposals, the unsuffixed name for matched targets. [Routes](results/timing_routes.csv) reports overreach per control passage; the R result is repeated only once per panel. The screen does not guarantee against inappropriate suggestions. [Timing panels](results/timing_panels.csv) also show a separate individual-rule replay without spelling restoration or the context screen.

## Scoring guide

- [requests.csv](results/requests.csv) lists the 906 document and 104 synthetic requests, with local server token counts, completion status and SHA-256 of the unmodified response text. There were 983 normal stops and 27 output-limit stops. The separate 42 evidence probes did not log usage; they are in the two diagnostic files below. Do not infer clinical quality or billing from token totals.
- [excerpts.csv](excerpts.csv): P = protocol/SAP target, N = review only, S = spreadsheet, H = later target, X = later review only. Each `lines` value is a single line, an inclusive range separated by a colon, or a semicolon-separated header and data row. Positions are from `read_study_document()`. Scope notes are not model inputs. A slash separates multiple expected time-window rules. Worksheet checks target only type, maximum text length and key, not the entire workbook.
- [score.R](score.R): Each expected assertion and delivered proposal can match at most once. Numeric spelling differences and key ordering are ignored. No unit conversion, invented filter, extra grouping, changed tolerance or assumed missing bound is accepted. A delivered rule requires a verbatim substring on the cited line. That proves location, not meaning. The excerpt scores measure parameter matches in selected text; page/retrieval hits additionally require the anchor line range. Header-only evidence is not a factual verification.
- [document_cases.csv](results/document_cases.csv): `exact` requires all targets and no extras. `extras` means all targets plus additional rules. `partial` means some but not all. A rejected response contributes no hits. `explicit_hold` requires a valid empty rules list with a nonempty raw unresolved list on a control. `empty` and `rejected` are separate. The package fills in uncited lines, so the augmented attribute alone is insufficient. The panel's `explicit_hold` count is informative only for control panels.
- [spec.R](spec.R) imports the two layouts independently of the labels and compares the selected targets. The storage family check is not a test of integrality, XPT byte width or CDISC conformance. Joint key missingness and duplication are reported separately. [execution.R](execution.R) exercises only clean exact matches from non-specification target cases with synthetic data, never on the Pilot files. Test confirmations are explicitly marked as automated synthetic fixtures.
- [pages.R](pages.R), [retrieval.R](retrieval.R) and [guard.R](guard.R) are research diagnostics. The deterministic support screen is not an approval gate. Other plausible assertions on an incompletely annotated page are not labeled false positives. The local XPTs were never included in evidence.
- [lexical.R](lexical.R) is a post-hoc, narrow R comparator. [Routing](results/routing.csv) simulates fallback on the **same** recorded replies when a candidate has no R proposal, regardless of whether either system was correct. The trigger is not aware of target annotations. Retrieval hits are counted by distinct reference anchor, not by number of times a parameter is repeated.
- [reviews.csv](results/reviews.csv): `sql` is a lexical check on the raw draft, including rejected replies. `request` accepts polite imperatives or questions; `question` requires a terminal question mark. `screen` further requires a citation, topic, marker check and no certainty warning. None establishes factuality. Interpret `placeholder` and `id_risk` as partial screens only. [reason_contrasts.csv](results/reason_contrasts.csv) and [evidence_scopes.csv](results/evidence_scopes.csv) contain model text from synthetic examples only, not reviewed scientific recommendations.
- The snapshot includes 496 general and 238 timing/transfer selected-document observations across configurations and repetitions. Modes ending in `14` are 14B, other modes ending in `4` are 4B, and unsuffixed modes are 14B. Original settings are called `stock`. `json` is the extra 14B JSON-object diagnostic, not the strict structured-output baseline. No pass changes the normal package or demo.
