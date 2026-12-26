# pmxdchk.ai 0.0.0.9000

* Run summaries order findings by the priority supplied by the core
  evidence interface, including lower-priority auxiliary duplicate events.
  Offline reviews have dedicated prompts for the three new checks.
  Scoped evidence and Enhanced QC preserve row alignment after PK endpoint
  selection. Rules using inferred event codes require manual review.

* `extract_study_facts()` extracts cited PK sampling windows and IV
  durations locally or with a separately approved model. R validates
  evidence before proposing rules. Conflicts and missing tolerances
  remain visible for review.
* `parse_data_spec()` reads structured dictionaries in R without a
  provider. Storage types, character limits, positions and keys are
  checked on the original input, including numeric SAS date storage.
* Enhanced QC adds dataset selection, local document search, separate
  model previews, editable timing scope, draft filtering and inspection
  of held facts. Finding reviews include bounded reason codes for selected
  checks and reject SQL-like queries and obvious placeholders.

* Offline `ai_mock()` and explicit Ollama, OpenAI, Azure OpenAI and
  compatible chat providers. The default scope is summary. Higher scopes
  require opt-in. Review requests are previewed and confirmed individually.
* `ai_review()` adds possible causes, potential modeling impact and run
  assessment. Related flags are computed locally. `benchmark_assistant()`
  exercises synthetic cases and includes a manual review worksheet.
* Enhanced QC reads study excerpts locally, proposes cited rules and
  executes selected assertions only after human approval. Results,
  decision provenance and exception rows are separate from core findings.
