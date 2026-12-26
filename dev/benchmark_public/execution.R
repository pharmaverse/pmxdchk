# Benchmark-only fixtures. They are not participant data, treatment advice,
# or evidence that the rule actually belongs in a given analysis.
fixture <- function(t, outside) {
  v <- as.numeric(split_parts(t$values))
  x <- data.frame(
    ID = 1, TIME = c(0, 1), EVID = c(1, 0), MDV = c(1, 0),
    AMT = c(100, 0), DV = c(NA, 1), CMT = c(1, 2),
    RATE = 0, DUR = 0, BLQ = 0
  )
  if (t$kind == "dose") {
    x$AMT[1] <- v[1] + outside
  } else if (t$kind == "duration") {
    x$DUR[1] <- v[1] + t$tolerance + outside
    x$RATE[1] <- 1
    x$AMT[1] <- x$DUR[1]
  } else if (t$kind == "eligibility") {
    x[[t$field]] <- v[2] + outside
  } else if (t$kind == "washout") {
    x$PERIOD <- 1L
    x <- rbind(x, transform(x, PERIOD = 2L, TIME = TIME + v[1] - outside))
  } else if (t$kind == "sample_window") {
    x$NTIME <- c(0, v[1])
    x$TIME[2] <- v[1] + v[3] + outside
  } else if (t$kind == "blq") {
    x$BLQ[2] <- 1
    x$DV[2] <- v[1] + outside
  } else if (t$kind == "study_type") {
    x$DUR[1] <- 1 - outside
  } else {
    stop("Unexpected fixture type.")
  }
  x
}

# Link exact matches to independent, predeclared targets. Never confirm a
# mismatched answer, a rule with unsupported scope, or a whole batch by default.
exercise <- function(proposal, index, document, target) {
  approved <- pmxdchk.ai::confirm_study_rules(
    proposal, index, "automated reference test (synthetic only)", document
  )
  with_unit <- nzchar(target$unit)
  name <- if (target$kind == "washout") "TIME" else target$field
  units <- if (with_unit) setNames(target$unit, name) else character()
  run <- function(outside) {
    pmxdchk::run_nmpk_checks(fixture(target, outside), mapping = character())
  }
  good <- run(FALSE)
  bad <- run(TRUE)
  before <- bad$status
  check <- function(f, u) pmxdchk.ai::run_enhanced_checks(f, approved, units = u)
  control <- check(good, units)
  seeded <- check(bad, units)
  no_unit <- if (with_unit) check(bad, character())$status else NA_character_
  stopifnot(identical(before, bad$status))
  data.frame(
    case = target$case, kind = target$kind, values = target$values,
    control = control$status, seeded = seeded$status, no_unit = no_unit,
    correct = control$status == "pass" && seeded$status == "flag" &&
      seeded$n_flagged > 0 && (!with_unit || no_unit == "review")
  )
}

exercise_matches <- function(root, corpus, mode, scores) {
  selected <- scores$cases
  rows <- lapply(which(selected$status == "exact" &
    selected$panel %in% c("study", "holdout_study")), function(i) {
    id <- selected$case[i]
    d <- corpus$excerpts[[id]]
    p <- readRDS(file.path(root, "runs", mode, paste0(id, ".rds")))$proposal
    expected <- targets[targets$case == id, ]
    do.call(rbind, lapply(seq_len(nrow(expected)), function(j) {
      k <- scores$matches[[id]][j]
      stopifnot(same_rule(expected[j, ], p[k, ]))
      data.frame(mode, exercise(p, k, d, expected[j, ]))
    }))
  })
  do.call(rbind, rows)
}
