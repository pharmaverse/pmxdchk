# Re-run the same inputs and known faults with the current checkout.
# Rscript --vanilla dev/benchmark_external/compare.R
source("dev/benchmark_external/inputs.R")
for (file in c("baseline", "challenges", "probes", "coverage", "crosschecks", "paired")) {
  source(file.path(root, paste0(file, ".R")))
}
out <- file.path(root, "comparison")
dir.create(out, showWarnings = FALSE)
save_counts <- function(x, name) {
  readr::write_csv(x, file.path(out, paste0(name, ".csv")), na = "")
}

# The two package namespaces are loaded sequentially. Retain no functions
# from the old namespace; row indices live only in this R process.
load_engine()
raw <- lapply(seq_len(nrow(sources)), function(i) read_source(sources[i, ]))
names(raw) <- sources$study
pk <- Map(function(x, i) pk_events(x, sources[i, ]), raw, seq_along(raw))
linear <- pk[names(pk) != "nimotuzumab"]
previous <- lapply(pk, pmxdchk::run_nmpk_checks)
old <- Map(reference_samples, linear, names(linear))
pkgload::unload("pmxdchk")
pkgload::load_all(".", quiet = TRUE, helpers = FALSE, export_all = FALSE)
stopifnot("CORE-TIME-005" %in% pmxdchk::check_catalogue()$check_id)
current <- fingerprint()

base <- score_inputs(raw, pk)
save_counts(base$baseline, "baseline")
save_counts(base$rules, "rules")
changes <- Map(function(x, study, before) {
  after <- pmxdchk::run_nmpk_checks(x)
  compare_runs(study, "version", x, x, before, after)
}, pk, names(pk), previous)
save_counts(dplyr::bind_rows(changes), "common_checks")
save_counts(dplyr::bind_rows(Map(coverage_audit, pk, names(pk))), "coverage")
save_counts(reference_audit(pk$ceftolozane), "co_dose_reference")
save_counts(split_drug_probe(pk$ceftolozane), "split_drug")
save_counts(mapping_audit(pk$ceftolozane), "analyte_mapping")
save_counts(duplicate_audit(pk$ceftolozane), "duplicates")
save_counts(timing_audit(pk$nimotuzumab), "timing")
scale_probe <- dv_scale_probe(pk$nimotuzumab)
transformed <- pmxdchk::run_nmpk_checks(pk$nimotuzumab, dv_scale = "log")
scale_rule <- attr(transformed, "results")[["CORE-OBS-005"]]
stopifnot(
  scale_rule$status %in% c("pass", "flag"),
  scale_rule$n_flagged == scale_probe$outliers[2]
)
save_counts(scale_probe, "dv_scale")
save_counts(replication_audit(pk), "replication")
save_counts(review_inputs(raw, pk), "review_inputs")
save_counts(new_targets(pk$nimotuzumab), "targeted_probes")
controls <- run_probes(pk)
controls$changed <- with(controls,
  before != after | before_n != after_n | lost > 0 | added > 0
)
save_counts(dplyr::summarise(
  dplyr::group_by(controls, study, probe), checks = dplyr::n(),
  evaluated = sum(before %in% c("pass", "flag")),
  changed = sum(changed), errors = sum(after == "error"), .groups = "drop"
), "controls")

trials <- dplyr::bind_rows(Map(challenge_study, pk, names(pk)))
stopifnot(
  all(trials$tested == trials$hit + trials$miss + trials$skip + trials$error),
  all(trials$eligible == trials$preflagged + trials$tested)
)
save_counts(trials, "challenges")
paired <- Map(paired_samples, linear, old, names(linear))
save_counts(dplyr::bind_rows(paired), "paired_samples")
stopifnot(identical(current, fingerprint()))
save_counts(data.frame(
  component = c("R", "reference", "reference_sha256", "candidate_sha256"),
  version = c(as.character(getRversion()), engine_revision, engine_hash, current)
), "environment")
