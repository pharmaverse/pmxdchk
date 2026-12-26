# Exploratory follow-up after the first-observation challenge.
# Run the unchanged rule directly on one changed observation at a time.
all_samples <- function(x, study) {
  message("All positive samples: ", study)
  prepared <- pmxdchk:::prepare_dataset(x)$data
  groups <- comparison_groups(prepared)
  cuts <- if (study == "nimotuzumab") 5 else c(5, 4, 3)
  settings <- lapply(cuts, function(cut) {
    th <- pmxdchk::default_thresholds()
    th$outlier_nmad <- cut
    th
  })
  get_flags <- function(z, th) {
    result <- pmxdchk:::check_obs_outliers(z, th)
    stopifnot(result$status %in% c("pass", "flag"))
    as.integer(result$flagged_records[[".rowid"]])
  }
  natural <- lapply(settings, function(th) get_flags(prepared, th))
  baseline <- natural[[1]]
  stopifnot(identical(sort(baseline), rule_hits(x)))
  common <- !groups$i %in% unique(unlist(natural))
  groups$first_target <- !duplicated(prepared$ID[groups$i])
  groups$preflagged <- groups$i %in% baseline
  groups$id <- prepared$ID[groups$i]
  scales <- c(dv_x10 = 10, dv_x100 = 100, dv_x0.01 = 0.01)
  results <- lapply(names(scales), function(challenge) {
    scale <- scales[[challenge]]
    changes <- lapply(groups$i, function(i) {
      if (i %in% baseline) {
        return(rep(FALSE, length(cuts) + 1L))
      }
      z <- prepared
      z$DV[i] <- z$DV[i] * scale
      flags <- get_flags(z, settings[[1]])
      other <- length(setdiff(flags, c(baseline, i))) > 0
      more <- vapply(settings[-1], function(th) i %in% get_flags(z, th), logical(1))
      c(other, i %in% flags, more)
    })
    m <- do.call(rbind, changes)
    scored <- data.frame(groups, new_elsewhere = m[, 1], hit = m[, 2])
    stopifnot(!any(scored$hit & (!scored$assessed | scored$preflagged)))
    counts <- dplyr::bind_rows(lapply(c("first", "all"), function(position) {
      sample <- if (position == "first") scored[scored$first_target, ] else scored
      tested <- sample[!sample$preflagged, ]
      per_id <- tapply(tested$hit, tested$id, mean)
      data.frame(
        study = study, challenge = challenge, position = position,
        positive = nrow(sample), preflagged = sum(sample$preflagged),
        tested = nrow(tested), assessed = sum(tested$assessed),
        hit = sum(tested$hit), missed_assessed = sum(tested$assessed & !tested$hit),
        too_few = sum(!tested$assessed),
        new_elsewhere = sum(tested$new_elsewhere),
        subjects = length(per_id), mean_subject_pct = round(100 * mean(per_id), 3)
      )
    }))
    thresholds <- if (length(cuts) > 1) {
      data.frame(
        study = study, challenge = challenge, cutoff = cuts,
        positive = nrow(groups), baseline_flags = lengths(natural),
        common_tested = sum(common), common_assessed = sum(common & groups$assessed),
        common_hit = colSums(m[common, -1, drop = FALSE])
      )
    }
    list(counts = counts, thresholds = thresholds)
  })
  list(
    samples = dplyr::bind_rows(lapply(results, "[[", "counts")),
    thresholds = dplyr::bind_rows(lapply(results, "[[", "thresholds"))
  )
}
