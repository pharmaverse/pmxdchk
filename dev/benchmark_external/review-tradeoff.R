# Optional, post hoc workload comparison on the same five linear-scale cohorts.
source("dev/benchmark_external/inputs.R")
source(file.path(root, "coverage.R"))
source(file.path(root, "paired.R"))
load_engine()
linear <- sources[sources$study != "nimotuzumab", ]
pk <- lapply(seq_len(nrow(linear)), function(i) {
  spec <- linear[i, ]
  pk_events(read_source(spec), spec)
})
names(pk) <- linear$study
original <- lapply(pk, rule_hits)
pkgload::unload("pmxdchk")
pkgload::load_all(".", quiet = TRUE, helpers = FALSE, export_all = FALSE)
current <- fingerprint()

tradeoff <- function(x, study, before) {
  message("Secondary cutoff and review workload: ", study)
  summaries <- lapply(c(0, 4, 3), function(cut) {
    pmxdchk::run_nmpk_checks(x, thresholds = list(review_nmad = cut))
  })
  stopifnot(all(vapply(summaries, function(f) !any(f$status == "error"), logical(1))))
  positive <- comparison_groups(x)$i
  baseline <- summaries[[1]]
  z <- attr(baseline, "dataset")$data
  hits <- function(f, id) attr(f, "results")[[id]]$flagged_records[[".rowid"]]
  subjects <- function(f) {
    flags <- attr(f, "results")[f$check_id[f$status == "flag"]]
    unique(unlist(lapply(flags, "[[", "subjects")))
  }
  high <- hits(baseline, "CORE-OBS-005")
  four <- hits(summaries[[2]], "CORE-OBS-007")
  three <- hits(summaries[[3]], "CORE-OBS-007")
  stopifnot(
    all(four %in% three), !length(intersect(high, three)),
    all(vapply(summaries, function(f) identical(hits(f, "CORE-OBS-005"), high), logical(1)))
  )
  targets <- setdiff(positive, c(before, high, three))
  th <- attr(summaries[[2]], "thresholds")
  results <- lapply(names(sample_scales), function(challenge) {
    include <- vapply(targets, function(i) {
      u <- z
      u$DV[i] <- u$DV[i] * sample_scales[[challenge]]
      r <- pmxdchk:::check_obs_outliers(u, th, review = TRUE)
      stopifnot(r$status %in% c("pass", "flag"))
      i %in% r$flagged_records[[".rowid"]]
    }, logical(1))
    data.frame(
      study = study, challenge = challenge, tested = length(targets),
      extra_hits_4 = sum(include), extra_rows_4 = length(four),
      extra_rows_3 = length(three), extra_subjects_4 = length(unique(x$ID[four])),
      extra_subjects_3 = length(unique(x$ID[three])),
      baseline_subjects = length(subjects(baseline)),
      newly_linked_4 = length(setdiff(subjects(summaries[[2]]), subjects(baseline))),
      newly_linked_3 = length(setdiff(subjects(summaries[[3]]), subjects(baseline)))
    )
  })
  dplyr::bind_rows(results)
}
rows <- dplyr::bind_rows(Map(tradeoff, pk, names(pk), original))
stopifnot(identical(fingerprint(), current))
readr::write_csv(rows, file.path(root, "comparison", "review_tradeoffs.csv"))
