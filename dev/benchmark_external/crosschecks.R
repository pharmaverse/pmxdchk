# Alternative distributions of the same studies, not additional cohorts.
compare_measurements <- function(x, reference, id) {
  obs <- x[x$EVID == 0, ]
  key <- paste(obs$ID, obs$TIME)
  ref <- paste(reference[[id]], reference$Time)
  stopifnot(!anyDuplicated(key), !anyDuplicated(ref))
  matched <- match(key, ref)
  hits <- rule_hits(x)
  same <- !is.na(matched) & obs$DV == reference$conc[matched]
  data.frame(
    obs = length(key), keys_matched = sum(!is.na(matched)),
    dv_matched = sum(same), flagged_dv = length(hits),
    flagged_dv_matched = sum(same[which(x$EVID == 0) %in% hits]),
    reference_extra_obs = sum(is.finite(reference$conc) & !ref %in% key)
  )
}

replication_audit <- function(pk) {
  remi <- pk$remifentanil
  alt <- as.data.frame(nlme::Remifentanil)
  cmp <- compare_measurements(remi, alt, "ID")
  dose <- remi[remi$EVID == 1, ]
  amt <- tapply(alt$Amt, alt$ID, sum)[as.character(dose$ID)]
  rate <- tapply(alt$Rate, alt$ID, max)[as.character(dose$ID)]
  same <- abs(dose$AMT - amt) < 1e-7 & abs(dose$RATE - rate) < 1e-7
  r <- attr(pmxdchk::run_nmpk_checks(remi), "results")[["CORE-DOSE-002"]]
  flagged <- which(remi$EVID == 1) %in% r$flagged_records$.rowid
  theo <- compare_measurements(pk$theophylline, datasets::Theoph, "Subject")
  rbind(
    data.frame(
      study = "remifentanil", cmp, doses = nrow(dose),
      dose_match = sum(same), dose_flags = sum(flagged),
      replicated_dose_flags = sum(same & flagged)
    ),
    data.frame(
      study = "theophylline", theo, doses = NA_integer_, dose_match = NA_integer_,
      dose_flags = NA_integer_, replicated_dose_flags = NA_integer_
    )
  )
}

# NUM is a record number in this file. Do not ignore NUM in the main run.
duplicate_audit <- function(x) {
  f <- pmxdchk::run_nmpk_checks(x)
  r <- attr(f, "results")[["CORE-STRUCT-005"]]
  rows <- r$flagged_records
  key <- c("ID", "TIME", "CMT", "EVID")
  groups <- split(rows, interaction(rows[key], drop = TRUE))
  omit <- c(".rowid", "NUM", "duplicate_type")
  just_num <- vapply(groups, function(group) {
    nrow(unique(group[, setdiff(names(group), omit)])) == 1 && !anyDuplicated(group$NUM)
  }, logical(1))
  data.frame(
    flags = nrow(rows), subjects = length(r$subjects), keys = length(groups),
    exact_rows = sum(rows$duplicate_type == "exact duplicate row"),
    obs = sum(rows$EVID == 0), doses = sum(rows$EVID == 1),
    other = sum(rows$EVID == 2 & rows$MDV == 1),
    keys_only_num_differs = sum(just_num)
  )
}

mapping_audit <- function(x) {
  variants <- list(
    cmt_only = x,
    documented_ids = dplyr::mutate(x,
      DVID = CMT, ANALYTE = ifelse(CMT == 1, "ceftolozane", "tazobactam")
    )
  )
  dplyr::bind_rows(lapply(names(variants), function(key) {
    z <- variants[[key]]
    f <- pmxdchk::run_nmpk_checks(z)
    drug <- drug_reference(z)
    since <- pmxdchk:::since_dose(attr(f, "dataset")$data)
    data.frame(
      input = key, multi_analyte = "Multi-analyte" %in% attr(f, "study_type"),
      cmp_002 = f$status[f$check_id == "CORE-CMP-002"],
      cmp_003 = f$status[f$check_id == "CORE-CMP-003"],
      reference_mismatches = sum(since$amount[drug$row] != drug$amt),
      first_mismatches = sum(since$first[drug$row] != drug$first),
      concentration_flags = f$n_flagged[f$check_id == "CORE-OBS-005"]
    )
  }))
}

# One explicit infusion per occasion and a continuous clock in this file.
# A mismatch prompts a check of the time origin, not a data correction.
timing_audit <- function(x) {
  dose <- which(x$EVID == 1)
  obs <- which(x$EVID == 0)
  key <- paste(x$ID, x$OCC)
  stopifnot(!anyDuplicated(key[dose]))
  occasion_dose <- dose[match(key[obs], key[dose])]
  last <- vapply(obs, function(i) {
    prior <- dose[x$ID[dose] == x$ID[i] & x$TIME[dose] < x$TIME[i]]
    prior[which.max(x$TIME[prior])]
  }, integer(1))
  stopifnot(identical(last, occasion_dose))
  elapsed <- x$TIME[obs] - x$TIME[last]
  gap <- abs(x$TAD[obs] - elapsed)
  derived <- pmxdchk:::since_dose(x)$time[obs]
  compare <- x
  compare$TAD[obs] <- elapsed
  full <- pmxdchk::run_nmpk_checks(x)
  probe <- pmxdchk::run_nmpk_checks(compare)
  changes <- compare_runs("nimotuzumab", "tad", x, compare, full, probe)
  data.frame(
    observations = length(obs), same_occasion_dose = sum(last == occasion_dose),
    gap_over_0_01h = sum(gap > 0.01), gap_over_24h = sum(gap > 24),
    affected_subjects = length(unique(x$ID[obs][gap > 0.01])),
    affected_occasions = length(unique(key[obs][gap > 0.01])),
    doses_with_nonzero_tad = sum(x$TAD[dose] != 0),
    internal_timing_mismatches = sum(abs(elapsed - derived) > 1e-8),
    checks_changed = sum(with(
      changes,
      before != after | before_n != after_n | lost > 0 | added > 0
    ))
  )
}

dv_scale_probe <- function(x) {
  y <- x
  obs <- y$EVID == 0
  y$DV[obs] <- exp(y$DV[obs])
  data.frame(
    interpretation = c("as_provided", "assumed_log_to_linear"),
    assessed = c(sum(comparison_groups(x)$assessed), sum(comparison_groups(y)$assessed)),
    outliers = c(length(rule_hits(x)), length(rule_hits(y)))
  )
}

# DOS is a candidate consistency field here, not a universal synonym for AMT.
dose_level_audit <- function(x) {
  d <- which(x$EVID == 1)
  first <- d[!duplicated(x$ID[d])]
  stopifnot(!anyNA(x$DOS[d]), all(x$AMT[d] == x$DOS[d]))
  dplyr::bind_rows(lapply(split(first, x$DOS[first]), function(i) {
    captured <- vapply(i, function(j) {
      y <- inject(x, "dose_x100", j)
      r <- attr(pmxdchk::run_nmpk_checks(y), "results")[["CORE-DOSE-002"]]
      stopifnot(r$status %in% c("pass", "flag"))
      j %in% r$flagged_records[[".rowid"]]
    }, logical(1))
    level <- x$DOS[i[1]]
    data.frame(
      dose_level = level, baseline_agreement = sum(x$DOS[d] == level),
      first_doses = length(i), detected = sum(captured),
      would_differ_from_dos = sum(x$AMT[i] * 100 != x$DOS[i])
    )
  }))
}
