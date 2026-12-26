# Run from the repository root with this revision of pmxdchk installed.
source("dev/assistant_preview.R")
example <- example_assistant()
findings <- pmxdchk::run_nmpk_checks(pmxdchk::adppk_corrupted)
flags <- findings$check_id[findings$status == "flag"]
stopifnot(
  !"pmxdchk.ai" %in% loadedNamespaces(),
  length(flags) == 18L,
  identical(example$mode, "preview"),
  identical(example$scope, "summary")
)
for (id in flags) {
  evidence <- pmxdchk::review_evidence(findings, id)
  draft <- example$review(evidence)
  stopifnot(
    identical(names(draft), c("explanation", "next_step", "draft_query")),
    all(vapply(draft, function(x) is.character(x) && nzchar(x), logical(1)))
  )
}
message("Matched ", length(flags), " teaching examples to built-in flags.")
