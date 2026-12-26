# Diagnostic reconstruction of CORE-OBS-005 group eligibility. These sources
# have positive dose references, no NTIME, no BLQ flags and at most one CMT key.
comparison_groups <- function(x, since = pmxdchk:::since_dose(x)) {
  stopifnot(!any(c("BLQ", "NTIME", "DVID", "ANALYTE") %in% names(x)))
  i <- which(x$EVID == 0 & x$MDV == 0 & is.finite(x$DV) & x$DV > 0)
  stopifnot(all(is.finite(since$time[i])), all(since$amount[i] > 0))
  drug <- if ("CMT" %in% names(x)) x$CMT[i] else 1
  group <- paste(drug, since$first[i], round(log2(since$time[i])))
  n <- as.integer(table(group)[group])
  ids <- tapply(x$ID[i], group, function(z) length(unique(z)))
  data.frame(
    i = i, group = group, n = n, distinct = as.integer(ids[group]),
    assessed = n >= pmxdchk::default_thresholds()$outlier_min_n,
    z = log(x$DV[i] / since$amount[i])
  )
}

# Sensitivity only: reproduce this rule on each reference assignment and check
# the unchanged reconstruction against the actual package's flagged rows.
outlier_rows <- function(g) {
  subsets <- split(which(g$assessed), g$group[g$assessed])
  cutoff <- pmxdchk::default_thresholds()$outlier_nmad
  sort(as.integer(unlist(lapply(subsets, function(idx) {
    values <- g$z[idx]
    delta <- abs(values - stats::median(values))
    g$i[idx][delta > cutoff * stats::mad(values)]
  }))))
}

rule_hits <- function(x) {
  result <- attr(pmxdchk::run_nmpk_checks(x), "results")[["CORE-OBS-005"]]
  stopifnot(result$status %in% c("pass", "flag"))
  sort(as.integer(result$flagged_records[[".rowid"]]))
}

coverage_audit <- function(x, study) {
  g <- comparison_groups(x)
  hits <- rule_hits(x)
  stopifnot(identical(hits, outlier_rows(g)))
  target <- g[!duplicated(x$ID[g$i]), ]
  eligible <- target[!target$i %in% hits, ]
  min_n <- pmxdchk::default_thresholds()$outlier_min_n
  data.frame(
    study = study, observations = sum(x$EVID == 0),
    positive = nrow(g), assessed = sum(g$assessed),
    small_group = sum(!g$assessed),
    rows_under_min_subjects = sum(g$assessed & g$distinct < min_n),
    first_targets = nrow(target), preflagged = nrow(target) - nrow(eligible),
    tested = nrow(eligible), assessed_targets = sum(eligible$assessed),
    targets_under_min_subjects = sum(eligible$assessed & eligible$distinct < min_n)
  )
}

attribution <- function(x) {
  original <- pmxdchk:::since_dose(x)
  ref <- drug_reference(x)
  hit <- rule_hits(x)
  stopifnot(length(hit) == 1)
  dplyr::bind_rows(lapply(c("neither", "amount", "first", "both"), function(change) {
    trial <- original
    if (change %in% c("amount", "both")) trial$amount[ref$row] <- ref$amt
    if (change %in% c("first", "both")) trial$first[ref$row] <- ref$first
    g <- comparison_groups(x, trial)
    flags <- outlier_rows(g)
    j <- match(hit, g$i)
    data.frame(
      corrected = change, assessed = sum(g$assessed),
      original_flag_group_n = g$n[j], original_flag_subjects = g$distinct[j],
      original_flag_assessed = g$assessed[j], original_flag_retained = hit %in% flags,
      total_flags = length(flags)
    )
  }))
}
