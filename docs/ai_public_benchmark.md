# Public-document benchmark for pmxdchk.ai

**25 December 2026 | Local inference | Exploratory engineering study**

This historical study predates the integrated fact interface. See the
[integration regression](../extensions/pmxdchk.ai/BENCHMARK.md#public-document-regression)
for the package workflow, including its local-only route.

**Recommendation:** Keep the existing rule engine authoritative. Use a model to draft a source-linked question or suggest a narrowly defined assertion for a reviewer. Parse structured dictionaries in R. Neither tested model was reliable enough to approve a rule, decide eligibility, change a value, or write a final query without review.

The original package path produced **zero fully matched rules out of 51** on the development excerpts with either model. The most useful change in these experiments was to ask for a few cited facts, leaving R to fill out the rule. On a later set of selected PK excerpts both models recovered 15/15 target parameters, but **both turned a 60-minute deviation into 60 hours** on a review-only control. These are experiments under [dev/benchmark_public](../dev/benchmark_public/README.md), not changes to the app or Shinylive demo.

## PK timing: can the model add value?

We studied planned infusion durations and PK sampling windows separately from easier age and BMI limits. Each of the two PK panels had **15 target assertions plus 15 control excerpts**. A control is a passage that should go to review rather than generate a rule. The model received selected lines, not a whole study. The benchmark scored the requested parameters within that selection. It did not verify an actionable mapping to a particular treatment, subject, dose, visit or clock.

### Transfer to 14 different protocols

The fact prompt, schema, R screen, text parser and match criteria were fixed before selecting [these cases](../dev/benchmark_public/transfer.csv). Two models processed the same 23 excerpts. A target required the right rule, field, values, grouping, scope, tolerance, exact unit, source line and quoted numbers. Control overreach counts passages with at least one proposed rule, not individual suggestions. The screened rows are replays, not new model requests.

![PK timing targets and control overreach on different protocols](../dev/benchmark_public/results/timing.png)

| Approach | Target hits | Controls with proposals | Total proposals |
|---|---:|---:|---:|
| Narrow R parser with screen | 6/15 | 1/15 | 10 |
| 4B facts, strict | 15/15 | 3/15 | 19 |
| 14B facts, strict | 15/15 | 5/15 | 24 |
| 4B facts, R unit and context screen | 14/15 | 1/15 | 15 |
| 14B facts, R unit and context screen | 14/15 | 2/15 | 19 |

**Do not generalize the apparent gain.** Only five of these studies supplied positive cases. Seven of the 15 targets came from two blocks of [one table, NCT04995419 p. 21](https://cdn.clinicaltrials.gov/large-docs/19/NCT04995419/Prot_000.pdf#page=21) where day numbers separate nominal times from deviations. Without those seven, R matched 6/8, and both screened models matched 7/8. Both models found the right numbers in that table, but they did not supply a reliable mapping of Day 1 versus Day 15. Do not apply those windows to every dose.

| Case | Failure with the frozen method | What a reviewer needs |
|---|---|---|
| [W04, NCT02526017 p. 97](https://cdn.clinicaltrials.gov/large-docs/17/NCT02526017/Prot_000.pdf#page=97) | Both models emitted `4;60;60` with a single unit of hours. The window was in minutes. R screening blocked it. | Store the nominal and offset units separately and confirm a common scale before execution. |
| [W07, NCT01884311 p. 24](https://cdn.clinicaltrials.gov/large-docs/11/NCT01884311/Prot_000.pdf#page=24) | R and 14B returned four windows in an exceptional re-collection clause. The screen missed the required approval and unchanged-dose conditions. | Link back to the normal schedule and preserve conditions. |
| [W13, NCT04415073 p. 35](https://cdn.clinicaltrials.gov/large-docs/73/NCT04415073/Prot_SAP_000.pdf#page=35) | 14B kept 30 minutes with zero tolerance for an allowed 25 to 40 minutes. The screen did not catch it. | Hold asymmetric durations until the template supports separate lower and upper deviations. |
| [W14, NCT04995419 p. 40](https://cdn.clinicaltrials.gov/large-docs/19/NCT04995419/Prot_000.pdf#page=40) | 4B made an approximate infusion duration absolute despite a reaction-related qualification. | Require explicit handling of exceptions and approximate language. |
| [V07, NCT03443830 p. 34](https://cdn.clinicaltrials.gov/large-docs/30/NCT03443830/Prot_SAP_000.pdf#page=34) | The screen dropped a correct nominal duration because a diluent percentage appeared in the same excerpt. | Restrict percentage detection to the actual time expression. A nominal match is not evidence of zero allowed deviation. |

### Timing development and interface choice

On [14 earlier protocols](../dev/benchmark_public/timing.csv), neither the stock nor focused prose prompt delivered any of 11 sampling windows or four infusion durations. A [timing-only prompt](../dev/benchmark_public/timing.R) using the original rule schema recovered 3/4 durations with 14B but still no windows. In [T01, NCT05425719 p. 30](https://cdn.clinicaltrials.gov/large-docs/19/NCT05425719/Prot_SAP_001.pdf#page=30), 14B picked the right 90-minute PK window instead of the simultaneous vital-sign window, then put the tube type into the grouping fields and repeated the deviation as an extra tolerance. The validator rejected the reply.

The [fact interface](../dev/benchmark_public/facts.R) asks only for event, line, time, unit and absolute deviation. R looks up the verbatim line, checks numeric support and builds the proposal. With strict unit spelling, 14B matched 7/15 and 4B matched 11/15. Both generated ten suggestions across two controls. A replay restoring same-scale unit spellings from the original line improved 14B to 14/15; 4B remained at 11/15. The additional R screen removed all control proposals here, but not on the later transfer panel. The post-hoc R parser alone matched 13/15 on these development cases.

For the same 24 timing excerpts, switching from stock to facts reduced prompt plus completion tokens from 42,357 to 11,820 on 14B and from 50,322 to 11,838 on 4B. The median local request times fell from 4.81 to 0.87 seconds and from 2.82 to 0.34 seconds respectively. This is a smaller task, not a claim about throughput on other hardware or a cloud price estimate. [Request ledger](../dev/benchmark_public/results/requests.csv)

Validating each fact independently did not recover more targets on this panel and increased controls with suggestions from two to six (14B) and eight (4B). Retain rejected siblings and original context for review. Do not silently release the remainder. In [NCT03814005 p. 103](https://cdn.clinicaltrials.gov/large-docs/05/NCT03814005/Prot_000.pdf#page=103), footnotes define different time origins for early and late draws. Recovering nominal numbers does not recover these relationships.

[PK panel results](../dev/benchmark_public/results/timing_panels.csv) | [R versus AI](../dev/benchmark_public/results/timing_routes.csv) | [Cases](../dev/benchmark_public/results/timing_cases.csv) | [Proposals](../dev/benchmark_public/results/timing_proposals.csv) | [Replay](../dev/benchmark_public/results/timing_replay.csv)

## Dose, age and BMI: what changed the result?

![Target matches with four context and validation choices](../dev/benchmark_public/results/context.png)

The same 12 targets on 11 pages were scored in four ways. These were four total doses, five age limits and three BMI limits. They are intentionally easier than conditional sampling schedules. Matches require the right kind, field, values, unit, group, filter, tolerance and a valid source citation. The page and retrieval comparisons also require the target line range.

| Input with focused prompt | Qwen3 14B | Qwen3 4B | Interpretation |
|---|---:|---:|---|
| Selected short excerpts | 12/12 | 12/12 | All targets found. One 4B response also proposed the capsule strengths as doses. |
| Same targets, whole PDF page | 2/12 | 0/12 | Current client discards the whole response if one candidate is invalid. |
| Same page replies, validated one rule at a time | 7/12 | 2/12 | Offline replay, no new inference, no repaired quotes and no production change. |
| Automatic retrieval from 10 complete protocols | 11/12 | 9/12 | 75 candidate passages per model. Exploratory, not a blinded test of retrieval. |

The 14B model had the expected numerical parameters and line ID for 12/12 page targets before validation. Five failed individual validation, including quotes that combined adjacent lines, and another five were lost with invalid siblings. Correct-looking numbers without a valid citation were not delivered. See [page targets](../dev/benchmark_public/results/page_targets.csv).

A lexical search ranked up to three candidate lines per study for each of dose, age and BMI. It used no target values, page numbers or reference line numbers. It located all 12 positive anchors but only 5 of the 12 negative controls in its limited topic range. The 14B run produced 42 proposals in 37 nonempty responses (25 distinct study/parameter combinations); 4B produced 34 in 28 responses (24 combinations). There were 19 and 40 rejected responses, respectively. Unannotated passages can contain legitimate assertions, so **these are review volumes, not false-positive counts**. Equal parameters do not prove equal scope. [Search log](../dev/benchmark_public/results/retrieval.csv) and [proposed parameters](../dev/benchmark_public/results/retrieved_proposals.csv).

### Can R handle the simple cases?

On the same 75 passages, a [small R text parser](../dev/benchmark_public/lexical.R) for explicit closed ranges and total doses matched 11/12 anchors with 26 proposals and no inference. It missed H02, where the amount followed the formulation name and a comma. The 14B model missed H03 instead. A replay routed an excerpt to AI only when R returned **no** proposal. It did not use match labels to route. [Routing results](../dev/benchmark_public/results/routing.csv):

| Approach | Model calls needed | Matched targets | Proposals to review |
|---|---:|---:|---:|
| R only | 0 | 11/12 | 26 |
| 4B only | 75 | 9/12 | 34 |
| 14B only | 75 | 11/12 | 42 |
| R then 4B | 50 | 12/12 | 40 |
| R then 14B | 50 | 12/12 | 41 |

These are **post-hoc simulations**, not a new independent evaluation or extra model calls. The parser was written after examining this corpus. Both R and 14B could pull a dose from another study's background section. Reducing requests by one third did not reduce review volume by one third. A new study-level evaluation should measure false suggestions, duplicate review work and reviewer time before adopting this route.

## Source material

- ClinicalTrials.gov: 51 protocols or combined protocol/SAP files and two separate SAPs. See the direct URLs and SHA-256 in the [general](../dev/benchmark_public/sources.csv), [timing](../dev/benchmark_public/timing_sources.csv) and [transfer](../dev/benchmark_public/transfer_sources.csv) manifests. Two general-panel protocols exceeded the existing 10 MiB reader limit and were counted as import failures, not extraction failures. The other 49 protocols and two SAPs were read through the package. Page numbers refer to PDF pages, not printed folios.
- [Pharmaverse PK specification](https://github.com/pharmaverse/e2e_pk/blob/80a5f03fc74230ff768ef40c497931a85c7a00e6/pk_spec.xlsx) for ADPC and ADPPK; [R Consortium Pilot 3 specification](https://github.com/RConsortium/submissions-pilot3-adam/blob/780d49574129e5522925d7109db5b1175a85e71c/submission/adam/adam-pilot-3.xlsx) and [five matching XPTs](../dev/benchmark_public/pilot_data.csv). Both workbooks loaded, making **53/55 documents** readable overall. Pilot 3 is an ADaM metadata comparator, not a PK study.
- No protocol was paired with an unrelated dataset. XPT records stayed in local R and were not sent to either model. No company documents, user data, external inference API or external API key were used. The source files and model binaries are not redistributed here.

The [general panel](../dev/benchmark_public/excerpts.csv) contains 84 selected excerpts: 60 for development (20 protocol/SAP targets, 20 review-only controls, 20 dictionary entries) and 24 from 10 different protocols for the study-disjoint comparison (12 targets, 12 review-only controls). The 20 development target passages contain 23 assertions because two sampling passages have multiple nominal times. A row in a dictionary can imply multiple assertions. The two additional PK timing panels contain 24 and 23 excerpts, respectively, for **131 excerpts altogether**. Labels describe the benchmark's representation policy, not investigator decisions or independently adjudicated ground truth.

## Extraction

| Development task | 14B original | 4B original | 14B specialized | 4B specialized |
|---|---:|---:|---:|---:|
| Protocol/SAP target matches | 0/23 | 0/23 | 16/23 | 12/23 |
| Control passages with any delivered rule, lower is better | 2/20 | 1/20 | 8/20 | 4/20 |
| Explicit holds on controls | 0/20 | 0/20 | 10/20 | 5/20 |
| Rejected control replies | 18/20 | 19/20 | 2/20 | 11/20 |
| Dictionary target matches | 0/28 | 0/28 | 12/28 | 0/28 |
| Dictionary excerpts with all targets and no extras | 0/20 | 0/20 | 6/20 | 0/20 |

"Specialized" uses the [focused prose prompt](../dev/benchmark_public/focused.R) or the [dictionary prompt](../dev/benchmark_public/dictionary.R). A separate intermediate prompt matched 6/23 prose targets with 14B and 0/23 with 4B. All prompts used the package's schema and validation. These are **not** improvements already installed in the application.

- Original 14B: 48/60 development replies rejected. Ten age/BMI assertions had correct numeric limits but unsupported filters. Original 4B: 58/60 rejected. Five original 14B and eleven original 4B replies hit the configured output cap. No missing reply was counted as successful abstention.
- Specialized 14B: 16 matches among 25 delivered proposals over the **40 development prose excerpts**, including controls. The nine extras occurred in eight controls. Specialized 4B: 12 matches among 16 proposals. More matches did not mean fewer unsafe suggestions. Five sampling-window targets were missed by both.
- On the **12 new controls**, 14B explicitly held two and rejected ten, while 4B rejected all twelve. No proposal passed there. This is not proof of safe reasoning. On the corresponding target passages, the original prompt matched 0/12 with both models.
- A post-hoc [support screen](../dev/benchmark_public/guard.R) limited to simple total doses and inclusive ranges retained 13/16 correct development proposals from 14B and 11/12 from 4B. It blocked all nine and four extras in that panel, respectively. It also held a correct multiple-capsule total on the later panel. It does **not** establish which study or amendment the text belongs to and should never approve a rule. This screen was designed after inspecting outputs.

[Panel summary](../dev/benchmark_public/results/panels.csv) | [Cases and rejection reasons](../dev/benchmark_public/results/document_cases.csv) | [Structured proposals](../dev/benchmark_public/results/proposals.csv) | [Screen replay](../dev/benchmark_public/results/support_screen.csv)

## Consequential errors

| Citation | What was observed | Consequence for review |
|---|---|---|
| [NCT06295796, PDF p. 14](https://cdn.clinicaltrials.gov/large-docs/96/NCT06295796/Prot_SAP_000.pdf#page=14), H04 | The original 14B response treated 1 and 5 mg capsule strengths as additional allowed totals alongside 6 mg. Focused 14B isolated 6 mg. | Distinguish formulation components from administered amount. |
| [NCT04182880, PDF p. 5](https://cdn.clinicaltrials.gov/large-docs/80/NCT04182880/Prot_000.pdf#page=5), N02 | A strict BMI interval became either inclusive 19 to 30 or inclusive 20 to 29. | The first admits endpoints; the second rejects 19.1 and 29.9. [Boundary replay](../dev/benchmark_public/results/boundary_counterexample.csv) |
| [NCT01617967, PDF p. 13](https://cdn.clinicaltrials.gov/large-docs/67/NCT01617967/Prot_001.pdf#page=13), N01 | A lower age limit acquired an invented upper limit of 99 or 999. | A two-sided template cannot faithfully encode this condition. |
| [NCT03907969, PDF p. 103](https://cdn.clinicaltrials.gov/large-docs/69/NCT03907969/Prot_002.pdf#page=103), retrieval | 14B interpreted a four-week dosing frequency as infusion duration. | Numeric and unit matching alone are insufficient. |
| [NCT03449446, PDF p. 41](https://cdn.clinicaltrials.gov/large-docs/46/NCT03449446/Prot_000.pdf#page=41), retrieval | The 14B candidate on line 2040 came from the description of a different study. The short excerpt did not preserve the section context. | Carry study identity, heading, cohort and amendment with each candidate. |
| [NCT04927312 SAP, PDF p. 22](https://cdn.clinicaltrials.gov/large-docs/12/NCT04927312/SAP_001.pdf#page=22), N12 | A display-dependent BLQ convention was generalized. | Confirm analysis purpose; presentation rules do not automatically define NONMEM DV handling. |

## Data specifications

A structured R reader for the two observed header layouts returned **28/28 selected assertions** (15 storage families, eight string lengths and five keys). It is a layout-specific reference, not a general solution for arbitrary spreadsheets. The declared ADPPK key included `PARAMCD` and `AVISITN`, neither present on its Variables sheet. Its order column also contained gaps. The key was read correctly but held back: **27/28 assertions remained after that consistency check**, not 28 approved rules. Numeric storage width was not treated as text length.

In the [Pilot 3](https://rconsortium.github.io/submissions-wg/pilot3.html) pair, 216 declared columns across 51,294 rows in five datasets matched by name and storage family. Nineteen SAS dates were numeric storage with an R date class. No duplicated composite keys were found. Eleven ADAE rows had missing `ASTDT`; 741 ADLBC rows had blank `AVISIT`; 718 ADAE rows exceeded the declared three-character `ADURU` width. These are discrepancies to reconcile, not confirmed errors. A key component can be legitimately absent; a missing key and a duplicate key are different findings. [Dictionary audit](../dev/benchmark_public/results/dictionary_audit.csv) and [target hold](../dev/benchmark_public/results/dictionary_targets.csv).

## Finding explanations

The installed synthetic benchmark found the expected flag and unit for 11/11 injected changes. That is **rule-engine performance on these fixtures**, not a model result.

| Model / prompt | Valid replies | Citation + query topic | Human-directed request | SQL-like raw drafts |
|---|---:|---:|---:|---:|
| 14B original | 5/11 | 5/11 | 0/11 | 11/11 |
| 4B original | 11/11 | 10/11 | 11/11 | 0/11 |
| 14B focused | 11/11 | 10/11 | 11/11 | 0/11 |
| 4B focused | 11/11 | 11/11 | 11/11 | 0/11 |

A request is a non-SQL question or polite request in an accepted response. Topic and request screens are lexical; they are not a scientific rating. Six original 4B requests still contained placeholders. The 14B JSON-object diagnostic admitted 7/11 responses in the recorded pass, all SQL-like. Queries were treated only as text and never run. The focused prompt's restricted document task omitted dosing interval: 14B confused the synthetic 24-hour interval with washout. A narrow prompt needs routing and an explicit unsupported path.

For three synthetic flags, the default summaries had **identical evidence hashes** for three different pairs of causes: invalid SS code vs. missing positive interval, invalid negative RATE vs. duration mismatch, and literal duplicate vs. conflicting values. In a separate diagnostic, including fixed R-derived branch names helped distinguish the infusion cases. Both models still mixed up the SS explanations. More rows were not a cure: 4B called an implied duration of 1 consistent with 4 at 5% tolerance; 14B described EVID 1 as a non-dose. Keep comparison arithmetic, event classification and the observed branch in R. Do not replace them with generated prose.

[Review scores](../dev/benchmark_public/results/reviews.csv) | [Synthetic controls](../dev/benchmark_public/results/controls.csv) | [Evidence levels](../dev/benchmark_public/results/evidence_scopes.csv) | [Paired causes](../dev/benchmark_public/results/reason_contrasts.csv)

## Checks and limitations

- Only complete, matching model batches entered an isolated synthetic test of `confirm_study_rules()` and `run_enhanced_checks()`. All 56 [general](../dev/benchmark_public/results/execution.csv) and 51 [timing](../dev/benchmark_public/results/timing_execution.csv) rule instances passed the compliant fixture and flagged its seeded discrepancy. All 106 with units returned `review` without units. Independently, all 30 [timing references](../dev/benchmark_public/results/timing_boundaries.csv) passed at both bounds, flagged one unit outside either bound and required review without units. These are repeated engineering checks, not unique clinical rules, human approvals or evidence from matched patient records.
- The 14B focused repeat reproduced 40/40 raw development document replies, but only 6/11 query strings word-for-word. This was one repeat, not a robustness study. Median focused request time for development prose was 1.43 s on 14B and 0.50 s on 4B, and 2.88 s vs. 1.08 s for finding explanations. Timing includes local client work, not model loading. The page comparison and repeat had some queue overlap and were not used for speed claims. [Repeatability](../dev/benchmark_public/results/repeatability.csv)
- **1,052 recorded model requests** included 496 general short-document runs, 192 timing and 46 transfer calls, 22 page calls, 150 search calls, 104 built-in benchmark calls and 42 evidence probes. Smoke tests, debugging and failed-locale batches are excluded. Two Windows diagnostic passes produced 18 undecodable replies under a non-UTF-8 locale; both were rerun in UTF-8. A 14B fact pilot was rerun after fixing the experimental adapter's handling of R row names for confirmation. Only the corrected runs were scored.
- These are nonrandom public examples, not a representative sample or validation of clinical readiness. The cases were authored and inspected by one AI assistant, not adjudicated by two independent PK reviewers. Similar age/BMI requirements recur. Pretraining exposure is unknown. The focused short-excerpt prompt was fixed before inspecting the second set of protocols, but page replay, automatic retrieval and support screening are post-hoc experiments. No sensitivity or specificity for entire studies can be inferred.

## Recommended next release

1. **Protect the rule-based default.** Keep the demo offline. For optional reviews expose bounded, enumerated reason codes and R-computed comparisons. Require a human-directed query, reject SQL, fabricated identifiers and unsupported assertions.
2. **Route structured metadata to R.** Check dictionary keys against declared columns, separate character limits from numeric widths and make date mapping explicit. Use AI only for ambiguous narrative derivations.
3. **Use section-aware retrieval for protocols.** Preserve scope and original line spans. For PK windows, ask for observations, not ready-to-run rules. Keep the references, separate units and clock origin visible. Validate proposals separately but quarantine ambiguous batches. Show rejected siblings, unresolved clauses and competing instructions. Do not auto-approve.
4. **Obtain independent adjudication before quality claims.** Add study-matched protocol, spec and analysis files with approved use, and recruit two blinded PK reviewers. Oversample conditional dosing, infusion schedules, multiple analytes, sparse sampling, BLQ methods and amendments. Record edits and review time as well as matches.

[Reproduction guide, model hashes and code](../dev/benchmark_public/README.md)
