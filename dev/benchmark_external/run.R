# Rscript --vanilla dev/benchmark_external/run.R
source("dev/benchmark_external/inputs.R")
source(file.path(root, "challenges.R"))
source(file.path(root, "baseline.R"))
source(file.path(root, "probes.R"))
source(file.path(root, "coverage.R"))
source(file.path(root, "all_samples.R"))
source(file.path(root, "crosschecks.R"))
load_engine()
out <- file.path(root, "results")
dir.create(out, showWarnings = FALSE)
write_results <- function(x, name) {
  file <- file.path(out, paste0(name, ".csv"))
  if ("--verify" %in% args) {
    if (name == "environment") return(invisible(NULL))
    reference <- read.csv(file, check.names = FALSE)
    current <- read.csv(text = readr::format_csv(x, na = ""), check.names = FALSE)
    if (!isTRUE(all.equal(current, reference))) stop("Baseline mismatch: ", name)
    message("Matched: ", name)
  } else {
    readr::write_csv(x, file, na = "")
  }
}
raw <- lapply(seq_len(nrow(sources)), function(i) read_source(sources[i, ]))
names(raw) <- sources$study
pk <- Map(function(x, i) pk_events(x, sources[i, ]), raw, seq_along(raw))

args <- commandArgs(trailingOnly = TRUE)
if (!"--diagnostics-only" %in% args) {
  trials <- dplyr::bind_rows(Map(challenge_study, pk, names(pk)))
  stopifnot(
    all(trials$tested == trials$hit + trials$miss + trials$skip + trials$error),
    all(trials$eligible == trials$preflagged + trials$tested)
  )
  write_results(trials, "challenges")
}

base <- score_inputs(raw, pk)
write_results(base$baseline, "baseline")
write_results(base$rules, "rules")
write_results(reference_audit(pk$ceftolozane), "co_dose_reference")
write_results(split_drug_probe(pk$ceftolozane), "split_drug")
write_results(attribution(pk$ceftolozane), "co_dose_attribution")
coverage <- dplyr::bind_rows(Map(coverage_audit, pk, names(pk)))
write_results(coverage, "coverage")
controls <- run_probes(pk)
controls$changed <- with(
  controls,
  before != after | before_n != after_n | lost > 0 | added > 0
)
summary <- dplyr::summarise(
  dplyr::group_by(controls, study, probe),
  checks = dplyr::n(),
  evaluated = sum(before %in% c("pass", "flag")),
  changed = sum(changed), errors = sum(after == "error"), .groups = "drop"
)
write_results(summary, "controls")
write_results(duplicate_audit(pk$ceftolozane), "duplicates")
write_results(replication_audit(pk), "replication")
write_results(mapping_audit(pk$ceftolozane), "analyte_mapping")
write_results(timing_audit(pk$nimotuzumab), "timing")
write_results(dv_scale_probe(pk$nimotuzumab), "dv_scale")
write_results(dose_level_audit(pk$nimotuzumab), "dose_levels")
packages <- c("pkgload", "digest", "nlme", "readr", "tibble", "dplyr", "rlang")
versions <- vapply(packages, function(p) as.character(utils::packageVersion(p)), character(1))
write_results(data.frame(
  component = c("R", "pmxdchk", "engine_sha256", packages),
  version = c(as.character(getRversion()), engine_revision, engine_hash, versions)
), "environment")
samples <- Map(all_samples, pk, names(pk))
write_results(dplyr::bind_rows(lapply(samples, "[[", "samples")), "sample_stress")
write_results(dplyr::bind_rows(lapply(samples, "[[", "thresholds")), "thresholds")
