# Each case starts from an unchanged event table, not from a previous case.
cases <- data.frame(
  challenge = c(
    "invalid_evid", "text_time", "duplicate", "backwards_time", "zero_dose",
    "missing_dv", "remove_doses", "remove_obs", "negative_rate", "zero_ii",
    "ss_on_obs", "dose_x100", "dv_x10", "dv_x100", "dv_x0.01"
  ),
  target = paste0("CORE-", c(
    "STRUCT-003", "STRUCT-002", "STRUCT-005", "TIME-001", "DOSE-001",
    "OBS-001", "DOSE-003", "DOSE-004", "DOSE-006", "DOSE-005",
    "DOSE-007", "DOSE-002", rep("OBS-005", 3)
  )),
  family = c(rep("consistency", 11), "dose_scale", rep("dv_scale", 3))
)

# Select in input order, without inspecting outlier flags.
case_rows <- function(x, id) {
  rows <- which(x$ID == id)
  obs <- rows[x$EVID[rows] == 0 & x$MDV[rows] == 0 & is.finite(x$DV[rows])]
  dose <- rows[x$EVID[rows] == 1 & is.finite(x$AMT[rows]) & x$AMT[rows] > 0]
  if (!length(dose) || !length(obs)) {
    stop("Expected both doses and observations in this source.")
  }
  cand <- obs[obs > 1]
  same <- x$ID[cand] == x$ID[cand - 1L]
  if ("OCC" %in% names(x)) {
    same <- same & x$OCC[cand] == x$OCC[cand - 1L]
  }
  later <- cand[same & x$TIME[cand] > x$TIME[cand - 1L]]
  infusion <- dose[which(x[["RATE"]][dose] > 0)]
  repeat_dose <- dose[which(x[["ADDL"]][dose] > 0 & x[["II"]][dose] > 0)]
  positive <- obs[x$DV[obs] > 0]
  c(
    invalid_evid = obs[1], text_time = obs[1], duplicate = obs[1],
    backwards_time = later[1], zero_dose = dose[1], missing_dv = obs[1],
    remove_doses = dose[1], remove_obs = obs[1], negative_rate = infusion[1],
    zero_ii = repeat_dose[1], ss_on_obs = obs[1], dose_x100 = dose[1],
    dv_x10 = positive[1], dv_x100 = positive[1], dv_x0.01 = positive[1]
  )
}

inject <- function(x, challenge, i) {
  same <- x$ID == x$ID[i]
  switch(challenge,
    invalid_evid = x$EVID[i] <- 9,
    text_time = x$TIME[i] <- "unreadable",
    duplicate = x <- x[append(seq_len(nrow(x)), i, after = i), ],
    backwards_time = x$TIME[i] <- x$TIME[i - 1L] - 0.001,
    zero_dose = x$AMT[i] <- 0,
    missing_dv = x$DV[i] <- NA_real_,
    remove_doses = x <- x[!(same & x$EVID == 1), ],
    remove_obs = x <- x[!(same & x$EVID == 0), ],
    negative_rate = x$RATE[i] <- -3,
    zero_ii = x$II[i] <- 0,
    ss_on_obs = x$SS[i] <- 1,
    dose_x100 = x$AMT[i] <- x$AMT[i] * 100,
    dv_x10 = x$DV[i] <- x$DV[i] * 10,
    dv_x100 = x$DV[i] <- x$DV[i] * 100,
    dv_x0.01 = x$DV[i] <- x$DV[i] * 0.01,
    stop("Unknown challenge")
  )
  x
}

time_errors <- function(result) {
  tab <- result$summary_table
  sum(tab$n_unparsable[tab$variable == "TIME"])
}

on_target <- function(result, challenge, i, id, before = NULL) {
  if (result$status != "flag") {
    return(FALSE)
  }
  rows <- result$flagged_records
  if (challenge == "text_time") {
    return(time_errors(result) > time_errors(before))
  }
  if (challenge %in% c("remove_doses", "remove_obs")) {
    return(as.character(id) %in% result$subjects)
  }
  if (challenge == "duplicate" && !is.null(before)) {
    exact <- rows$.rowid[rows$duplicate_type == "exact duplicate row"]
    return(all(c(i, i + 1L) %in% exact))
  }
  i %in% rows$.rowid
}

flag_ids <- function(f) {
  f$check_id[f$kind == "check" & f$status == "flag"]
}

score_one <- function(x, baseline, scenario, i) {
  challenge <- scenario$challenge
  target <- scenario$target
  id <- x$ID[i]
  before <- attr(baseline, "results")[[target]]
  if (!before$status %in% c("pass", "flag")) {
    stop("Unavailable baseline: ", target, " ", before$status)
  }
  if (on_target(before, challenge, i, id)) {
    return(data.frame(outcome = "preflagged", other_flags = 0L, errors = 0L))
  }
  changed <- inject(x, challenge, i)
  f <- pmxdchk::run_nmpk_checks(changed)
  after <- attr(f, "results")[[target]]
  outcome <- if (after$status %in% c("error", "skip")) {
    after$status
  } else if (on_target(after, challenge, i, id, before)) {
    "hit"
  } else {
    "miss"
  }
  data.frame(
    outcome = outcome,
    other_flags = length(setdiff(flag_ids(f), c(target, flag_ids(baseline)))),
    errors = sum(f$status == "error")
  )
}

challenge_study <- function(x, study) {
  base <- pmxdchk::run_nmpk_checks(x)
  stopifnot(!"SS" %in% names(x))
  ss <- dplyr::mutate(x, SS = 0)
  ss_base <- pmxdchk::run_nmpk_checks(ss)
  ids <- unique(x$ID)
  targets <- lapply(ids, function(id) case_rows(x, id))
  stopifnot(identical(names(targets[[1]]), cases$challenge))
  scores <- lapply(seq_len(nrow(cases)), function(j) {
    scenario <- cases[j, ]
    idx <- vapply(targets, function(x) x[[j]], numeric(1))
    idx <- idx[!is.na(idx)]
    message(study, ": ", scenario$challenge, " (", length(idx), ")")
    if (!length(idx)) {
      return(NULL)
    }
    with_ss <- scenario$challenge == "ss_on_obs"
    trials <- dplyr::bind_rows(lapply(idx, function(i) {
      if (with_ss) score_one(ss, ss_base, scenario, i) else score_one(x, base, scenario, i)
    }))
    counts <- table(factor(trials$outcome, c("preflagged", "hit", "miss", "skip", "error")))
    data.frame(
      study = study, scenario, eligible = length(idx),
      preflagged = counts[["preflagged"]], tested = length(idx) - counts[["preflagged"]],
      hit = counts[["hit"]], miss = counts[["miss"]], skip = counts[["skip"]],
      error = counts[["error"]], other_flag_runs = sum(trials$other_flags > 0),
      all_errors = sum(trials$errors), row.names = NULL
    )
  })
  dplyr::bind_rows(scores)
}
