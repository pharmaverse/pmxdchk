# Extended diagnostics. No per-person values or record identifiers are written.
review_inputs <- function(raw, pk) {
  dplyr::bind_rows(lapply(names(pk), function(study) {
    endpoint <- if (study == "remifentanil") 1 else NULL
    from_file <- pmxdchk::run_nmpk_checks(raw[[study]], pk_ytype = endpoint)
    imported <- attr(from_file, "dataset")$data
    core <- c("ID", "EVID", "MDV", "TIME", "AMT", "DV")
    for (v in core) stopifnot(isTRUE(all.equal(imported[[v]], pk[[study]][[v]])))
    review <- pmxdchk::run_nmpk_checks(pk[[study]], thresholds = list(review_nmad = 3))
    r <- attr(review, "results")
    high <- r[["CORE-OBS-005"]]$flagged_records[[".rowid"]]
    medium <- r[["CORE-OBS-007"]]$flagged_records[[".rowid"]]
    stopifnot(!length(intersect(high, medium)))
    data.frame(
      study = study, source_rows = nrow(raw[[study]]), kept_rows = nrow(imported),
      selected_ytype = if (is.null(endpoint)) NA_real_ else endpoint,
      completed = sum(from_file$kind == "check" & from_file$status %in% c("pass", "flag")),
      high = length(high), additional = length(medium),
      duplicate_priority = r[["CORE-STRUCT-005"]]$severity,
      errors = sum(c(from_file$status, review$status) == "error")
    )
  }))
}

new_targets <- function(x) {
  # Independent time origin, not the package's matching helper.
  obs <- which(x$EVID == 0)
  dose <- which(x$EVID == 1)
  key <- paste(x$ID, x$OCC)
  j <- dose[match(key[obs], key[dose])]
  expected <- obs[abs(x$TIME[obs] - x$TIME[j] - x$TAD[obs]) > 0.01]
  f <- pmxdchk::run_nmpk_checks(x, mapping = c(PLANAMT = "DOS"))
  r <- attr(f, "results")
  flagged <- r[["CORE-TIME-005"]]$flagged_records[[".rowid"]]
  stopifnot(
    setequal(expected, flagged), r[["CORE-DOSE-008"]]$status == "pass",
    all(x$AMT[dose] == x$DOS[dose])
  )
  first <- dose[!duplicated(x$ID[dose])]
  hits <- vapply(first, function(i) {
    z <- inject(x, "dose_x100", i)
    res <- attr(pmxdchk::run_nmpk_checks(z, mapping = c(PLANAMT = "DOS")), "results")
    vapply(c("CORE-DOSE-002", "CORE-DOSE-008"), function(id) {
      stopifnot(res[[id]]$status %in% c("flag", "pass"))
      i %in% res[[id]]$flagged_records[[".rowid"]]
    }, logical(1))
  }, logical(2))
  data.frame(
    study = "nimotuzumab", observations = length(obs), tad_differences = length(expected),
    tad_hits = length(intersect(expected, flagged)), tad_extra = length(setdiff(flagged, expected)),
    doses_compared = length(dose), unmodified_dose_flags = r[["CORE-DOSE-008"]]$n_flagged,
    injected = length(first), distribution_hits = sum(hits[1, ]),
    reference_hits = sum(hits[2, ]), combined_hits = sum(colSums(hits) > 0)
  )
}

sample_scales <- c(dv_x10 = 10, dv_x100 = 100, dv_x0.01 = 0.01)

# Run the actual frozen implementation before unloading its namespace.
reference_samples <- function(x, study) {
  message("Reference sample challenge: ", study)
  z <- pmxdchk:::prepare_dataset(x)$data
  g <- comparison_groups(z)
  primary <- rule_hits(x)
  settings <- pmxdchk::default_thresholds()
  hits <- lapply(sample_scales, function(mult) {
    vapply(g$i, function(i) {
      changed <- z
      changed$DV[i] <- changed$DV[i] * mult
      r <- pmxdchk:::check_obs_outliers(changed, settings)
      stopifnot(r$status %in% c("flag", "pass"))
      i %in% r$flagged_records[[".rowid"]]
    }, logical(1))
  })
  list(primary = primary, groups = g, hits = hits)
}

paired_samples <- function(x, old, study) {
  message("Matched sample challenge: ", study)
  z <- pmxdchk:::prepare_dataset(x)$data
  current <- comparison_groups(z)
  stopifnot(identical(old$groups$i, current$i))
  settings <- pmxdchk::default_thresholds()
  settings$review_nmad <- 3
  evidence <- function(z, extra = FALSE) {
    r <- pmxdchk:::check_obs_outliers(z, settings, review = extra)
    stopifnot(r$status %in% c("flag", "pass"))
    r$flagged_records[[".rowid"]]
  }
  high <- evidence(z)
  medium <- evidence(z, TRUE)
  stopifnot(!length(intersect(high, medium)))
  common <- !current$i %in% union(old$primary, c(high, medium))
  default <- !current$i %in% union(old$primary, high)
  prior <- !current$i %in% old$primary
  updated <- !current$i %in% high
  dplyr::bind_rows(lapply(names(sample_scales), function(challenge) {
    mult <- sample_scales[[challenge]]
    matched <- vapply(seq_len(nrow(current)), function(j) {
      i <- current$i[j]
      changed <- z
      changed$DV[i] <- changed$DV[i] * mult
      old_flag <- old$hits[[challenge]][j]
      high_flag <- i %in% evidence(changed)
      medium_flag <- i %in% evidence(changed, TRUE)
      stopifnot(!(high_flag && medium_flag))
      c(old_flag, high_flag, medium_flag)
    }, logical(3))
    old_rows <- matched[1, ]
    new_rows <- matched[2, ]
    combined <- new_rows | matched[3, ]
    stopifnot(!any(old_rows & !old$groups$assessed), !any(combined & !current$assessed))
    subjects <- x$ID[current$i[common]]
    subject_mean <- function(hit) round(100 * mean(tapply(hit[common], subjects, mean)), 4)
    data.frame(
      study = study, challenge = challenge, old_tested = sum(prior),
      old_hits = sum(old_rows & prior), new_tested = sum(updated),
      new_hits = sum(new_rows & updated),
      paired_default = sum(default), old_default = sum(old_rows & default),
      new_default = sum(new_rows & default), paired_review = sum(common),
      old_assessed = sum(common & old$groups$assessed),
      new_assessed = sum(common & current$assessed),
      old_high = sum(common & old_rows), new_high = sum(common & new_rows),
      new_medium = sum(common & matched[3, ]), combined = sum(common & combined),
      gained = sum(common & combined & !old_rows), lost = sum(common & !combined & old_rows),
      lost_small_group = sum(common & old_rows & !current$assessed),
      subjects = length(unique(subjects)), old_subject_pct = subject_mean(old_rows),
      new_subject_pct = subject_mean(new_rows), combined_subject_pct = subject_mean(combined)
    )
  }))
}
