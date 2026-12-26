# The source dictionary explicitly links both doses and samples by CMT here.
# This small reference implementation expands the schedule independently.
drug_reference <- function(x) {
  obs <- which(x$EVID == 0)
  dose <- which(x$EVID == 1)
  schedule <- dplyr::bind_rows(lapply(dose, function(i) {
    repeats <- 0:x$ADDL[i]
    data.frame(
      id = x$ID[i], drug = x$CMT[i], row = i, amt = x$AMT[i],
      time = x$TIME[i] + repeats * x$II[i], repeats = repeats
    )
  }))
  dplyr::bind_rows(lapply(obs, function(i) {
    drug <- schedule[schedule$id == x$ID[i] & schedule$drug == x$CMT[i], ]
    drug <- drug[order(drug$time, drug$row), ]
    before <- drug$time < x$TIME[i] | (drug$time == x$TIME[i] &
      (drug$row < i | drug$repeats > 0))
    if (!any(before)) stop("Unmatched sample in the combination study")
    pos <- max(which(before))
    data.frame(
      row = i, cmt = x$CMT[i], amt = drug$amt[pos],
      elapsed = x$TIME[i] - drug$time[pos], first = pos == 1
    )
  }))
}

reverse_co_doses <- function(x) {
  dose <- which(x$EVID == 1)
  pairs <- split(dose, paste(x$ID[dose], x$TIME[dose]))
  stopifnot(all(lengths(pairs) == 2), all(vapply(pairs, function(i) {
    diff(i) == 1 && setequal(x$CMT[i], c(1, 3))
  }, logical(1))))
  pos <- seq_len(nrow(x))
  for (pair in pairs) pos[pair] <- rev(pair)
  x[pos, ]
}

reference_audit <- function(x) {
  ref <- drug_reference(x)
  orders <- list(original = x, reversed = reverse_co_doses(x))
  dplyr::bind_rows(lapply(names(orders), function(mode) {
    z <- orders[[mode]]
    ref2 <- drug_reference(z)
    stopifnot(identical(ref, ref2))
    used <- pmxdchk:::since_dose(z)
    dplyr::bind_rows(lapply(split(ref, ref$cmt), function(y) {
      i <- y$row
      data.frame(
        dose_order = mode, cmt = y$cmt[1], observations = nrow(y),
        source_amt = unique(y$amt), used_amt = unique(used$amount[i]),
        amount_mismatch = sum(!is.finite(used$amount[i]) | used$amount[i] != y$amt),
        elapsed_mismatch = sum(!is.finite(used$time[i]) | abs(used$time[i] - y$elapsed) > 1e-8),
        first_mismatch = sum(is.na(used$first[i]) | used$first[i] != y$first)
      )
    }))
  }))
}

# Row and subject sets are matched in the original file's coordinate system.
evidence <- function(r, rows, ids) {
  if (r$status != "flag") {
    return(character())
  }
  if (nrow(r$flagged_records) > 0L && ".rowid" %in% names(r$flagged_records)) {
    return(paste0("r", rows[r$flagged_records$.rowid]))
  }
  if (length(r$subjects)) {
    pos <- match(r$subjects, as.character(ids))
    stopifnot(!anyNA(pos))
    return(paste0("s", pos))
  }
  stop("No locatable positive evidence for ", r$check_id)
}

compare_runs <- function(study, probe, x, y, a, b, order = seq_len(nrow(y))) {
  checks <- a$check_id[a$kind == "check"]
  before <- attr(a, "results")
  after <- attr(b, "results")
  changes <- lapply(checks, function(id) {
    r <- before[[id]]
    s <- after[[id]]
    left <- evidence(r, seq_len(nrow(x)), unique(x$ID))
    right <- evidence(s, order, unique(y$ID))
    data.frame(
      study = study, probe = probe, check_id = id, unit = r$unit,
      before = r$status, after = s$status,
      before_n = r$n_flagged, after_n = s$n_flagged,
      lost = length(setdiff(left, right)), added = length(setdiff(right, left))
    )
  })
  dplyr::bind_rows(changes)
}

run_probes <- function(pk) {
  results <- list()
  for (study in names(pk)) {
    x <- pk[[study]]
    a <- pmxdchk::run_nmpk_checks(x)
    controls <- list(
      recode_id = dplyr::mutate(x, ID = 10000 - match(ID, unique(ID))),
      dv_unit = dplyr::mutate(x, DV = DV * 1000)
    )
    if (study == "remifentanil") {
      controls$minutes_to_hours <- dplyr::mutate(x, TIME = TIME / 60, RATE = RATE * 60)
    }
    if (study == "ceftolozane") controls$dose_order <- reverse_co_doses(x)
    for (probe in names(controls)) {
      y <- controls[[probe]]
      pos <- if (probe == "dose_order") match(y$NUM, x$NUM) else seq_len(nrow(x))
      stopifnot(setequal(pos, seq_len(nrow(x))))
      b <- pmxdchk::run_nmpk_checks(y)
      results[[paste(study, probe)]] <- compare_runs(study, probe, x, y, a, b, pos)
    }
  }
  dplyr::bind_rows(results)
}

# Never combine independently fitted drug-specific distributions into a
# single count without matching each original observation index.
split_drug_probe <- function(x) {
  dose_order <- list(original = x, reversed = reverse_co_doses(x))
  out <- lapply(names(dose_order), function(mode) {
    z <- dose_order[[mode]]
    full <- pmxdchk::run_nmpk_checks(z)
    pooled <- attr(full, "results")[["CORE-OBS-005"]]
    dplyr::bind_rows(lapply(c(1, 3), function(drug) {
      pos <- which(z$CMT == drug)
      parts <- pmxdchk::run_nmpk_checks(z[pos, ])
      split <- attr(parts, "results")[["CORE-OBS-005"]]
      stopifnot(all(c(pooled$status, split$status) %in% c("pass", "flag")))
      left <- intersect(pos, pooled$flagged_records[[".rowid"]])
      right <- pos[split$flagged_records[[".rowid"]]]
      data.frame(
        dose_order = mode, cmt = drug, pooled_flags = length(left),
        split_flags = length(right), common_flags = length(intersect(left, right)),
        pooled_only = length(setdiff(left, right)), split_only = length(setdiff(right, left))
      )
    }))
  })
  dplyr::bind_rows(out)
}
