# The benchmark cases, by the domain of the check they are about. The
# datasets come from the builders in helper-benchmark.R; each case changes
# one thing in one of them.

benchmark_cases <- function() {
  c(
    cases_structure(), cases_time(), cases_dosing(), cases_observations(),
    cases_covariates(), cases_compartments(), cases_occasions(),
    cases_pooled(), cases_exclusion(), cases_time_boundaries(),
    cases_sampling_boundaries(), cases_pooled_boundaries(),
    cases_blq_intervals(), cases_external_review()
  )
}

# Synthetic examples of mechanisms seen in external validation. No study rows.
cases_external_review <- function() {
  tad <- "CORE-TIME-005"
  dose <- "CORE-DOSE-008"
  high <- "CORE-OBS-005"
  review <- "CORE-OBS-007"
  dup <- "CORE-STRUCT-005"
  core <- "CORE-STRUCT-001"
  paired <- data.frame(
    ID = rep(1:8, each = 6), TIME = c(0, 0, 1, 1, 9, 9),
    CMT = c(1, 3), AMT = c(80, 40, 0, 0, 0, 0), RATE = c(40, 20, 0, 0, 0, 0),
    EVID = c(1, 1, 0, 0, 0, 0), MDV = c(1, 1, 0, 0, 0, 0),
    ADDL = c(2, 1, 0, 0, 0, 0), II = c(8, 12, 0, 0, 0, 0),
    TAD = c(0, 0, 1, 1, 1, 9), DV = c(0, 0, 12, 6, 14, 3)
  )
  bad_tad <- spike <- paired
  bad_tad$TAD[6] <- 1
  spike$DV[3] <- 1200
  reversed <- spike[order(spike$ID, spike$TIME, -spike$CMT), ]
  unmatched <- paired
  unmatched$CMT <- c(1, 3, 2, 4, 2, 4)
  keyed <- unmatched
  keyed$DRUGID <- c("A", "B")
  ref <- data.frame(
    ID = rep(1:12, each = 3), TIME = c(0, 1, 6),
    AMT = rep(c(25, 50, 100, 200), each = 9) * c(1, 0, 0),
    EVID = c(1, 0, 0), MDV = c(1, 0, 0), DV = c(0, 10, 5)
  )
  ref$PLANAMT <- ref$AMT
  ref$DV <- ref$DV * rep(ref$AMT[ref$EVID == 1], each = 3) / 25
  bad_dose <- ref
  bad_dose$AMT[1] <- bad_dose$AMT[1] * 100
  grid <- paired[rep(3, 2), ]
  grid$EVID <- 2
  grid$MDV <- 1
  grid$DV <- 0
  grid$TAD <- 0
  grid <- rbind(paired[1:4, ], grid, paired[5:48, ])
  grid$NUM <- seq_len(nrow(grid))
  state_change <- grid
  state_change$CMT[5:6] <- -1
  band <- data.frame(
    ID = rep(1:9, each = 3), TIME = c(0, 1, 4), AMT = c(25, 0, 0),
    DV = c(0, 1, 1), MDV = c(1, 0, 0), EVID = c(1, 0, 0)
  )
  band$DV[band$TIME == 1] <- exp(c(-1, -1, -1, 0, 0, 1, 1, 6, 10))
  quiet <- band
  quiet$DV[quiet$TIME == 1] <- exp(c(-1, -1, -1, 0, 0, 1, 1, 2, 3))
  moderate <- band
  moderate$DV[26] <- exp(2)
  settings <- list(thresholds = list(review_nmad = 3))
  raw <- data.frame(
    ID = 1, TIME = c(0, 1, 1, 2), AMT = c(40, NA, NA, NA),
    CONC = c(NA, 150, 8, 4), YTYPE = c(NA, 2, 1, 1)
  )
  raw_tad <- raw
  raw_tad$TAD <- c(NA, NA, 1, 3)
  log_dv <- spike
  samples <- log_dv$EVID == 0
  log_dv$DV[samples] <- log(log_dv$DV[samples])
  list(
    bench_case(
      "paired-product-tad", tad, "Different repeat intervals for two products",
      paste(
        "Two infusions start together but repeat at 8 and 12 hours.",
        "At hour 9 the elapsed times of 1 and 9 hours are both correct."
      ),
      paired, subject = 1, watch = c(tad, high, "CORE-TIME-002", dup)
    ),
    bench_case(
      "separate-product-keys", tad, "Doses and samples use different CMTs",
      "DRUGID links each observed compartment to its own dosing compartment.",
      keyed, subject = 1, watch = c(tad, high, "CORE-OBS-004")
    ),
    bench_case(
      "unclear-product-keys", tad, "Two doses without a reliable product key",
      paste(
        "The two dosing compartments match neither sample compartment.",
        "No applicable history is known. Skip, do not borrow a denominator."
      ),
      unmatched, subject = 1, watch = c(tad, high, "CORE-OBS-004"),
      skip = c(tad, high, "CORE-OBS-004")
    ),
    bench_case(
      "wrong-product-tad", tad, "TAD borrowed from the other infusion",
      "At hour 9 product B has not repeated. Its TAD of 1 should be 9.",
      bad_tad, flag = tad, rows = list("CORE-TIME-005" = 6),
      evidence = list("CORE-TIME-005" = list(
        expected_tad = 9, tad_difference = -8
      )),
      subject = 1, changed = 6
    ),
    bench_case(
      "paired-product-outlier", high, "Dose for simultaneous products",
      paste(
        "A sample in compartment 1 is high. Its reference is 80, not the last",
        "dose of 40 in compartment 3. There are eight first samples."
      ),
      spike, flag = high, rows = list("CORE-OBS-005" = 3),
      subject = 1, changed = 3,
      priority = c("CORE-OBS-005" = "High"),
      evidence = list("CORE-OBS-005" = list(
        reference_amount = 80, group_records = 8, group_subjects = 8
      ))
    ),
    bench_case(
      "paired-product-reversed", high, "Same product, opposite order at ties",
      "Reversing ties moves the high sample to row 4. Its dose remains 80.",
      reversed, flag = high, rows = list("CORE-OBS-005" = 4),
      subject = 1, changed = 4,
      evidence = list("CORE-OBS-005" = list(
        reference_amount = 80, group_records = 8, group_subjects = 8
      ))
    ),
    bench_case(
      "small-product-groups", high, "Four samples per group, minimum five",
      "Despite a large spike, no group meets the minimum. TAD still runs.",
      spike[1:24, ], subject = 1, changed = 3, watch = c(high, tad),
      skip = high
    ),
    bench_case(
      "log-product-outlier", high, "Explicit natural-log concentrations",
      paste(
        "After back-transformation the high sample is 1200.",
        "Its product-specific dose is 80 and normalized DV is 15."
      ),
      log_dv, subject = 1, changed = 3, settings = list(dv_scale = "log"),
      flag = high, rows = list("CORE-OBS-005" = 3),
      evidence = list("CORE-OBS-005" = list(
        reference_amount = 80, dose_normalized_dv = 15
      ))
    ),
    bench_case(
      "dose-reference-levels", dose, "Four dose levels match the reference",
      "Three subjects per level. All twelve doses match the paired amount.",
      ref, subject = 1, watch = c(dose, "CORE-DOSE-002")
    ),
    bench_case(
      "dose-reference-inflated", dose, "A hundredfold dose discrepancy",
      paste(
        "The first dose is 100 times its reference. The broad dose range",
        "hides it, but both normalized concentrations warrant review."
      ),
      bad_dose, subject = 1, changed = 1, flag = c(dose, high),
      rows = list("CORE-DOSE-008" = 1, "CORE-OBS-005" = 2:3),
      watch = c(dose, high, "CORE-DOSE-002"),
      evidence = list("CORE-DOSE-008" = list(amount_ratio = 100))
    ),
    bench_case(
      "grid-event-pair", dup, "Auxiliary events with unique row numbers",
      "Only NUM differs on these EVID 2 rows. Retain both at medium priority.",
      grid, subject = 1, changed = 5:6, flag = dup,
      rows = list("CORE-STRUCT-005" = 5:6),
      priority = c("CORE-STRUCT-005" = "Medium")
    ),
    bench_case(
      "grid-state-change", dup, "Repeated events switch off a compartment",
      "A negative CMT can change model state. Keep high priority.",
      state_change, subject = 1, changed = 5:6, flag = dup,
      rows = list("CORE-STRUCT-005" = 5:6),
      priority = c("CORE-STRUCT-005" = "High")
    ),
    bench_case(
      "review-band-clear", review, "No signal at either concentration cutoff",
      "All samples are inside the lower cutoff. Both checks should run.",
      quiet, settings = settings, watch = c(high, review)
    ),
    bench_case(
      "review-band-only", review, "An intermediate concentration deviation",
      "Only the one-hour sample of subject 8 is between the two cutoffs.",
      moderate, subject = 8, settings = settings, flag = review, changed = 23,
      rows = list("CORE-OBS-007" = 23), watch = c(high, review),
      priority = c("CORE-OBS-007" = "Medium")
    ),
    bench_case(
      "review-band-disjoint", review, "Two levels of concentration review",
      "An intermediate and a high deviation should each appear only once.",
      band, settings = settings, changed = c(23, 26), flag = c(high, review),
      rows = list("CORE-OBS-005" = 26, "CORE-OBS-007" = 23),
      priority = c("CORE-OBS-005" = "High", "CORE-OBS-007" = "Medium")
    ),
    bench_case(
      "review-band-disabled", review, "Secondary review is opt-in",
      "An intermediate signal is not a high outlier. Extra review is off.",
      moderate, subject = 8, changed = 23,
      watch = c(high, review), skip = review
    ),
    bench_case(
      "mixed-endpoint-import", core, "Separate PK from another endpoint",
      paste(
        "Choose YTYPE 1. Keep the dose and two PK samples.",
        "Separate AMT and concentration rows allow event derivation. The",
        "source is still missing EVID and MDV."
      ),
      raw, settings = list(pk_ytype = "1"), flag = core, subject = 1,
      targets = list("CORE-STRUCT-001" = c("EVID", "MDV")),
      watch = c(core, dup, "CORE-OBS-001", "CORE-OBS-006")
    ),
    bench_case(
      "mixed-endpoint-row", tad, "Trace a discrepancy to the original row",
      paste(
        "After choosing YTYPE 1 the last sample is the third retained row.",
        "Report the TAD discrepancy against source row 4, not row 3."
      ),
      raw_tad, settings = list(pk_ytype = "1"), subject = 1, changed = 4,
      flag = c(core, tad), rows = list("CORE-TIME-005" = 4),
      targets = list("CORE-STRUCT-001" = c("EVID", "MDV")),
      evidence = list("CORE-TIME-005" = list(expected_tad = 2))
    )
  )
}

# The row of one record of a subject.
bench_row <- function(data, id, time, evid = 0) {
  which(data$ID == id & data$TIME == time & data$EVID == evid)
}

cases_time_boundaries <- function() {
  unreadable <- partial <- bench_rich(1)
  unreadable$TIME <- "unknown"
  partial$TIME[3:5] <- c("4", "unknown", "1")
  parsing <- c("CORE-STRUCT-002", "CORE-STRUCT-006")
  targets <- list("CORE-STRUCT-002" = "TIME", "CORE-STRUCT-006" = "TIME")
  timed <- c(
    "CORE-TIME-001", "CORE-TIME-002", "CORE-TIME-003",
    "CORE-OBS-004", "CORE-OBS-005", "CORE-STRUCT-005"
  )
  before <- data.frame(
    ID = 1, PERIOD = c(1, 1, 1, 2, 2, 2, 2, 2),
    TIME = c(0, 1, 2, 0, 0.25, 0.25, 1, 2),
    EVID = c(1, 0, 0, 3, 0, 1, 0, 0), MDV = c(1, 0, 0, 1, 0, 1, 0, 0),
    DV = c(0, 100, 80, 0, 1, 0, 10, 8), AMT = c(100, 0, 0, 0, 0, 10, 0, 0)
  )
  after <- before
  after[5:6, ] <- before[6:5, ]
  order_checks <- c("CORE-OBS-004", "CORE-OCC-001", "CORE-TIME-001")
  list(
    bench_case(
      "time-unreadable", "CORE-TIME-001", "No usable clock",
      paste(
        "Every TIME was exported as unknown. The parsing and missingness",
        "checks should report TIME. No ordering or timed comparison is",
        "possible, even though dose and concentration values are present."
      ),
      unreadable, flag = parsing, targets = targets, subject = 1,
      watch = c(parsing, timed), skip = timed
    ),
    bench_case(
      "time-gap-decrease", "CORE-TIME-001", "A reversal across a missing time",
      paste(
        "The times in rows 3 to 5 are 4, unknown and 1. The unreadable",
        "time is a separate issue. The next usable time still decreases."
      ),
      partial, flag = c(parsing, "CORE-TIME-001"), targets = targets,
      rows = list("CORE-TIME-001" = 5), subject = 1, changed = 3:5
    ),
    bench_case(
      "tie-before-dose", "CORE-OBS-004", "Sample just before a tied dose",
      paste(
        "After a reset, the sample precedes the dose at the same time.",
        "It is 10% of the second period peak of 10, above the 5% cutoff.",
        "The first period peak of 100 is not the reference."
      ),
      before, flag = "CORE-OBS-004", rows = list("CORE-OBS-004" = 5),
      subject = 1, changed = 5:6, watch = order_checks
    ),
    bench_case(
      "tie-after-dose", "CORE-OBS-004", "Sample just after a tied dose",
      paste(
        "The same reset and peaks as in the before-dose case. Only rows",
        "5 and 6 are exchanged. The dose now precedes the sample, so it",
        "is not a predose concentration."
      ),
      after, subject = 1, changed = 5:6, watch = order_checks
    )
  )
}

cases_sampling_boundaries <- function() {
  data <- bench_crossover(4)
  names(data)[names(data) == "OCC"] <- "PERIOD"
  second <- data$ID == 5 & data$PERIOD == 2
  blq <- bench_blq()
  list(
    bench_case(
      "one-in-period-two", "CORE-OBS-006", "One sample in period 2",
      paste(
        "Subject 5 has ten quantifiable samples in period 1 and one in",
        "period 2. Every other subject has ten in each. Only the second",
        "period of subject 5 needs review."
      ),
      data[!second | data$TIME <= 0.5, ], flag = "CORE-OBS-006",
      targets = list("CORE-OBS-006" = "ID=5, PERIOD=2, n_quantifiable=1"),
      subject = 5
    ),
    bench_case(
      "two-in-period-two", "CORE-OBS-006", "Exactly two samples in period 2",
      paste(
        "One additional sample at hour 1 brings subject 5 to the default",
        "minimum of two quantifiable samples in period 2. This alone does",
        "not establish that the design is adequate for a particular model."
      ),
      data[!second | data$TIME <= 1, ], subject = 5
    ),
    bench_case(
      "blq-without-limit", "CORE-OBS-002", "BLQ flags without a limit",
      paste(
        "The last sample is marked BLQ. There is no LLOQ column, so a",
        "comparison to the limit is unavailable. The location of the BLQ",
        "in the profile can still be checked."
      ),
      blq[names(blq) != "LLOQ"], subject = 1,
      watch = c("CORE-OBS-002", "CORE-OBS-003"), skip = "CORE-OBS-002"
    )
  )
}

cases_pooled_boundaries <- function() {
  matched <- function(n, proportional = FALSE) {
    id <- rep(seq_len(2 * n), each = 4)
    second <- id > n
    data.frame(
      STUDYID = ifelse(second, "B", "A"), ID = id,
      TIME = c(0, 0.99, 1.01, 2), NTIME = c(0, 1, 1, 2),
      EVID = c(1, 0, 0, 0), MDV = c(1, 0, 0, 0),
      AMT = c(100, 0, 0, 0) * ifelse(second & proportional, 3, 1),
      DV = c(0, 9, 11, 8) * ifelse(second, if (proportional) 3 else 1000, 1)
    )
  }
  split <- bench_rich(2)
  split$STUDYID <- ifelse(split$ID == 1 & split$EVID == 0, "B", "A")
  incomplete <- bench_rich(10)
  incomplete$STUDYID <- ifelse(incomplete$EVID == 1, "", "A")
  mixed <- matched(5, proportional = TRUE)
  mixed <- mixed[!(mixed$ID %in% c(5, 10) & mixed$NTIME == 2), ]
  late <- mixed$STUDYID == "B" & mixed$NTIME == 2
  mixed$DV[late] <- mixed$DV[late] * 10
  list(
    bench_case(
      "study-on-samples", "CORE-DOSE-003", "Study name only on sample rows",
      paste(
        "Ten globally unique IDs each have one dose and ten samples.",
        "Only the samples carry STUDYID. There is a single known study",
        "for each ID, so blanks must not create a second subject."
      ),
      incomplete, subject = 1, changed = which(incomplete$EVID == 1),
      watch = c(
        "CORE-DOSE-003", "CORE-DOSE-004", "CORE-OBS-006", "CORE-INT-001"
      )
    ),
    bench_case(
      "dose-in-other-study", "CORE-INT-001", "A dose in the wrong study",
      paste(
        "ID 1 has only a dose in A and only samples in B. The reused ID",
        "makes the combined profile look complete. It cannot supply the",
        "missing dose in B or the missing samples in A."
      ),
      split, flag = c(
        "CORE-INT-001", "CORE-DOSE-003", "CORE-DOSE-004", "CORE-OBS-006"
      ),
      subjects = list("CORE-INT-001" = 1),
      targets = list(
        "CORE-DOSE-003" = "STUDYID=B, ID=1",
        "CORE-DOSE-004" = "STUDYID=A, ID=1",
        "CORE-OBS-006" = "STUDYID=A, ID=1, n_quantifiable=0"
      ),
      subject = 1
    ),
    bench_case(
      "four-per-study", "CORE-INT-003", "Four subjects, eight repeated samples",
      paste(
        "Each study has four subjects measured twice near nominal hour 1.",
        "Study B reports concentrations 1000 times as large. Neither time",
        "point has five distinct subjects per study, and there are no",
        "covariates to compare. The concentration comparison must skip."
      ),
      matched(4), skip = "CORE-INT-003"
    ),
    bench_case(
      "five-per-study", "CORE-INT-003", "Five subjects and a unit shift",
      paste(
        "With one more subject in each study, both nominal times now meet",
        "the comparison minimum. The same dose and a 1000-fold shift in",
        "concentration warrant a review of DV/AMT."
      ),
      matched(5), flag = "CORE-INT-003",
      targets = list("CORE-INT-003" = "DV/AMT")
    ),
    bench_case(
      "one-matched-time", "CORE-INT-003", "Only one eligible sampling time",
      paste(
        "At hour 1, five subjects in each study have paired measurements.",
        "B has three times the dose and concentration, so DV/AMT agrees.",
        "At hour 2, the ratio differs tenfold but each study has only four.",
        "The comparison should pass for hour 1 and omit hour 2."
      ),
      mixed, changed = which(late)
    )
  )
}

cases_blq_intervals <- function() {
  explicit <- data.frame(
    ID = 1, TIME = c(0, 12, 13, 23.9, 24, 25),
    EVID = c(1, 1, 0, 0, 1, 0), MDV = c(1, 1, 0, 1, 1, 0),
    AMT = c(100, 50, 0, 0, 100, 0), DV = c(0, 0, 6, NA, 0, 10),
    BLQ = c(0, 0, 0, 1, 0, 0), LLOQ = 0.1
  )
  implied <- explicit[-5, ]
  implied$ADDL <- c(1, 0, 0, 0, 0)
  implied$II <- c(24, 0, 0, 0, 0)
  reset <- implied
  reset$EVID[2] <- 4
  checks <- c("CORE-OBS-003", "CORE-OBS-002")
  list(
    bench_case(
      "explicit-trough", "CORE-OBS-003", "Trough before an explicit dose",
      paste(
        "A 50 mg dose at hour 12 supplements two 100 mg doses at 0 and 24.",
        "The BLQ at 23.9 hours ends its interval. The quantifiable sample",
        "at hour 25 follows a new dose."
      ),
      explicit, subject = 1, watch = checks, changed = 4:5
    ),
    bench_case(
      "scheduled-trough", "CORE-OBS-003", "Trough before a scheduled dose",
      paste(
        "ADDL and II encode the hour 24 dose. The extra dose at hour 12",
        "does not cancel the scheduled dose. The BLQ at 23.9 hours is",
        "still a trough, just as with an explicit dose at hour 24."
      ),
      implied, subject = 1, changed = c(1, 4),
      watch = c(checks, "CORE-DOSE-005")
    ),
    bench_case(
      "reset-cancels-repeat", "CORE-OBS-003", "Reset before a scheduled dose",
      paste(
        "The dose at hour 12 now resets the system. The earlier repeat",
        "at hour 24 no longer applies. The BLQ at 23.9 hours is between",
        "quantifiable samples at 13 and 25 hours in the same interval."
      ),
      reset, subject = 1, changed = c(2, 4), flag = "CORE-OBS-003",
      rows = list("CORE-OBS-003" = 4), watch = c(checks, "CORE-DOSE-005")
    )
  )
}

cases_structure <- function() {
  rich <- bench_rich()
  core <- rich[
    order(-rich$ID, rich$TIME), c("ID", "TIME", "EVID", "MDV", "DV", "AMT")
  ]
  rownames(core) <- NULL

  no_amount <- rich[names(rich) != "AMT"]

  text_dv <- rich
  text_row <- bench_row(text_dv, 4, 168)
  text_dv$MDV[text_row] <- 1
  text_dv$DV <- as.character(text_dv$DV)
  text_dv$DV[text_row] <- "BLQ"

  as_text <- rich
  as_text[] <- lapply(as_text, as.character)

  bad_event <- rich
  event_row <- bench_row(bad_event, 9, 2)
  bad_event$EVID[event_row] <- 5

  other_event <- rbind(rich, data.frame(
    ID = unique(rich$ID), TIME = 36, EVID = 2, MDV = 1, DV = NA, AMT = 0,
    WT = 60 + unique(rich$ID)
  ))
  other_event <- other_event[order(other_event$ID, other_event$TIME), ]
  rownames(other_event) <- NULL

  copy_row <- bench_row(rich, 11, 8)
  copied <- rbind(rich[seq_len(copy_row), ], rich[copy_row:nrow(rich), ])
  rownames(copied) <- NULL

  reassayed <- copied
  reassayed$DV[copy_row + 1] <- signif(reassayed$DV[copy_row] * 1.1, 4)

  no_weight <- rich
  no_weight$WT[no_weight$ID == 6] <- NA

  blank <- rich
  blank$DV[blank$EVID == 1] <- NA
  blank$AMT[blank$EVID == 0] <- NA

  two_resets <- bench_crossover(evid = 4)
  is_reset <- function(data) data$ID == 2 & data$OCC == 2 & data$EVID == 4
  extra <- two_resets[is_reset(two_resets), ]
  extra$TIME <- 24
  two_resets <- rbind(two_resets, extra)
  two_resets <- two_resets[
    order(two_resets$ID, two_resets$OCC, two_resets$TIME, -two_resets$EVID),
  ]
  rownames(two_resets) <- NULL
  reset_rows <- which(is_reset(two_resets))

  tail_rows <- which(rich$ID == 3 & rich$TIME >= 48)
  after <- max(which(rich$ID == 5))
  split <- rich[c(
    setdiff(seq_len(after), tail_rows), tail_rows,
    seq(after + 1, nrow(rich))
  ), ]
  rownames(split) <- NULL
  split_start <- which(split$ID == 3 & split$TIME == 48)

  list(
    bench_case(
      "no-mdv", "CORE-STRUCT-001", "No MDV column",
      paste(
        "A dataset without MDV, as tools other than NONMEM write it. The",
        "column is reported as missing and the other checks still run."
      ),
      rich[names(rich) != "MDV"],
      flag = "CORE-STRUCT-001", targets = list("CORE-STRUCT-001" = "MDV"),
      subject = 1
    ),
    bench_case(
      "no-amt", "CORE-STRUCT-001", "No AMT column",
      "The dose amounts were left out when the dataset was written.",
      no_amount,
      flag = "CORE-STRUCT-001", targets = list("CORE-STRUCT-001" = "AMT"),
      subject = 1,
      watch = c("CORE-STRUCT-001", "CORE-OBS-005")
    ),
    bench_case(
      "core-only", "CORE-STRUCT-001", "Six core variables, descending IDs",
      paste(
        "Only the six core variables are supplied. Each subject has one",
        "dose and ten observations in a single block. The blocks are in",
        "descending subject order, with time increasing within each block."
      ),
      core,
      watch = c(
        "CORE-STRUCT-001", "CORE-STRUCT-008", "CORE-DOSE-003", "CORE-DOSE-004"
      )
    ),
    bench_case(
      "text-in-dv", "CORE-STRUCT-002", "Text in the concentration column",
      paste(
        "One concentration below the limit of quantification is written",
        "as the text BLQ. NONMEM cannot read it."
      ),
      text_dv,
      flag = "CORE-STRUCT-002", targets = list("CORE-STRUCT-002" = "DV"),
      subject = 4, changed = text_row
    ),
    bench_case(
      "numbers-as-text", "CORE-STRUCT-002", "Numbers stored as text",
      paste(
        "Every column is of character type, as after reading a file",
        "without type conversion, and every value is a number."
      ),
      as_text,
      subject = 1
    ),
    bench_case(
      "invalid-evid", "CORE-STRUCT-003", "EVID that NONMEM does not know",
      "One observation of subject 9 has EVID 5.",
      bad_event,
      flag = "CORE-STRUCT-003",
      rows = list("CORE-STRUCT-003" = event_row),
      subject = 9, changed = event_row
    ),
    bench_case(
      "other-event", "CORE-STRUCT-003", "Other-type event records",
      paste(
        "Every subject has a record with EVID 2 at 36 hours, as used to",
        "ask for a prediction or to change a covariate. It is neither a",
        "dose nor an observation."
      ),
      other_event,
      subject = 1, changed = which(other_event$EVID == 2)
    ),
    bench_case(
      "duplicate-row", "CORE-STRUCT-005", "A record entered twice",
      "The 8-hour sample of subject 11 is in the dataset twice.",
      copied,
      flag = "CORE-STRUCT-005",
      rows = list("CORE-STRUCT-005" = copy_row + 0:1),
      subject = 11, changed = copy_row + 0:1
    ),
    bench_case(
      "repeat-assay", "CORE-STRUCT-005", "Two results for one sample",
      paste(
        "The 8-hour sample of subject 11 has two records with different",
        "concentrations, as when a repeated assay result is kept next to",
        "the first."
      ),
      reassayed,
      flag = "CORE-STRUCT-005",
      rows = list("CORE-STRUCT-005" = copy_row + 0:1),
      subject = 11, changed = copy_row + 0:1
    ),
    bench_case(
      "parent-and-metabolite", "CORE-STRUCT-005",
      "Parent and metabolite at the same time",
      paste(
        "Two analytes measured in every sample: two records share the",
        "subject and the time, and differ in DVID and compartment."
      ),
      bench_analytes(),
      subject = 1,
      watch = c("CORE-STRUCT-005", "CORE-CMP-002", "CORE-CMP-003")
    ),
    bench_case(
      "missing-covariate", "CORE-STRUCT-006", "Covariate missing in a subject",
      paste(
        "Subject 6 has no weight. NONMEM reads a blank covariate as zero."
      ),
      no_weight,
      flag = "CORE-STRUCT-006", targets = list("CORE-STRUCT-006" = "WT"),
      subject = 6, changed = which(no_weight$ID == 6)
    ),
    bench_case(
      "expected-blanks", "CORE-STRUCT-006", "Blanks where nothing is expected",
      paste(
        "DV is blank on dose records and AMT is blank on observation",
        "records. Nothing is missing that the record should carry."
      ),
      blank,
      subject = 1,
      watch = c("CORE-STRUCT-006", "CORE-DOSE-001", "CORE-OBS-001")
    ),
    bench_case(
      "two-resets", "CORE-STRUCT-007", "Two reset doses in one period",
      paste(
        "Subject 2 has a second reset dose (EVID 4) a day into the second",
        "period. A reset empties every compartment. The concentrations",
        "show no second dose, so the samples after it are outliers for",
        "their time after dose."
      ),
      two_resets,
      flag = c("CORE-STRUCT-007", "CORE-OBS-005"),
      rows = list("CORE-STRUCT-007" = reset_rows),
      subjects = list("CORE-OBS-005" = 2),
      subject = 2, changed = reset_rows
    ),
    bench_case(
      "split-subject", "CORE-STRUCT-008", "Records of a subject in two blocks",
      paste(
        "The last three records of subject 3 come after the records of",
        "subject 5. NONMEM starts a new individual each time ID changes,",
        "so subject 3 is read as two individuals."
      ),
      split,
      flag = "CORE-STRUCT-008",
      rows = list("CORE-STRUCT-008" = split_start),
      subject = 3, changed = which(split$ID == 3 & split$TIME >= 48)
    )
  )
}

cases_time <- function() {
  rich <- bench_rich()

  swapped <- rich
  pair <- c(bench_row(rich, 8, 2), bench_row(rich, 8, 4))
  swapped[pair, ] <- rich[rev(pair), ]

  dose_row <- bench_row(rich, 15, 0, evid = 1)
  twice <- rbind(rich[seq_len(dose_row), ], rich[dose_row:nrow(rich), ])
  rownames(twice) <- NULL
  twice$AMT[dose_row + 1] <- 50

  two_routes <- cbind(rich, CMT = ifelse(rich$EVID == 1, 1, 2))
  bolus <- two_routes[two_routes$EVID == 1, ]
  bolus$CMT <- 2
  bolus$AMT <- 10
  two_routes <- rbind(two_routes, bolus)
  two_routes <- two_routes[
    order(two_routes$ID, two_routes$TIME, -two_routes$EVID, two_routes$CMT),
  ]
  rownames(two_routes) <- NULL

  early_dose <- rich
  early_row <- bench_row(rich, 4, 0, evid = 1)
  early_dose$TIME[early_row] <- -1

  predose <- rbind(
    data.frame(
      ID = unique(rich$ID), TIME = -0.5, EVID = 0, MDV = 1, DV = NA, AMT = 0,
      WT = 60 + unique(rich$ID)
    ),
    rich
  )
  predose <- predose[order(predose$ID, predose$TIME), ]
  rownames(predose) <- NULL

  nominal <- bench_nominal()
  late <- nominal
  late_row <- which(late$ID == 10 & late$NTIME == 12)
  late$TIME[late_row] <- 20

  list(
    bench_case(
      "time-out-of-order", "CORE-TIME-001", "Two records in the wrong order",
      paste(
        "The 4-hour record of subject 8 comes before the 2-hour record.",
        "NONMEM stops at a TIME lower than that of the record before."
      ),
      swapped,
      flag = "CORE-TIME-001",
      rows = list("CORE-TIME-001" = pair[2]),
      subject = 8, changed = pair
    ),
    bench_case(
      "dose-entered-twice", "CORE-TIME-002", "Two doses at the same time",
      paste(
        "Subject 15 has two dose records at time zero, of 100 and of 50.",
        "They share the key of a record, so the duplicate check flags",
        "them as well."
      ),
      twice,
      flag = c("CORE-TIME-002", "CORE-STRUCT-005"),
      rows = list(
        "CORE-TIME-002" = dose_row + 0:1, "CORE-STRUCT-005" = dose_row + 0:1
      ),
      subject = 15, changed = dose_row + 0:1
    ),
    bench_case(
      "two-routes", "CORE-TIME-002", "Doses by two routes at the same time",
      paste(
        "Every subject gets an oral dose into compartment 1 and an",
        "intravenous dose into compartment 2 at time zero."
      ),
      two_routes,
      subject = 1, changed = which(two_routes$EVID == 1),
      watch = c("CORE-TIME-002", "CORE-STRUCT-005")
    ),
    bench_case(
      "negative-dose-time", "CORE-TIME-003", "Dose at a negative time",
      paste(
        "The dose of subject 4 is at -1 hour instead of 0. The first",
        "samples are then an hour later after the dose than those of the",
        "other subjects, and are outliers for that time."
      ),
      early_dose,
      flag = c("CORE-TIME-003", "CORE-OBS-005"),
      rows = list("CORE-TIME-003" = early_row),
      subjects = list("CORE-OBS-005" = 4),
      subject = 4, changed = early_row
    ),
    bench_case(
      "predose-sample-time", "CORE-TIME-003", "Predose samples",
      paste(
        "Every subject has a sample half an hour before the dose, at a",
        "negative time, without a quantifiable concentration."
      ),
      predose,
      subject = 1, changed = which(predose$TIME < 0)
    ),
    bench_case(
      "late-sample", "CORE-TIME-004", "Sample taken eight hours late",
      paste(
        "The 12-hour sample of subject 10 has an actual time of 20 hours.",
        "The other samples are within two minutes of their nominal time."
      ),
      late,
      flag = "CORE-TIME-004",
      rows = list("CORE-TIME-004" = late_row),
      subject = 10, changed = late_row
    ),
    bench_case(
      "sampling-windows", "CORE-TIME-004", "Samples within their window",
      paste(
        "Actual times up to two minutes before or after the nominal time,",
        "as in any study."
      ),
      nominal,
      subject = 1, watch = c("CORE-TIME-004", "CORE-OBS-005")
    )
  )
}

cases_dosing <- function() {
  rich <- bench_rich()

  zero_dose <- rich
  zero_row <- bench_row(rich, 3, 0, evid = 1)
  zero_dose$AMT[zero_row] <- 0

  amount_on_sample <- rich
  sample_row <- bench_row(rich, 5, 1)
  amount_on_sample$AMT[sample_row] <- 100

  loading <- bench_multidose(first = 1000)

  unit_dose <- bench_multidose()
  dose_row <- bench_row(unit_dose, 7, 48, evid = 1)
  unit_dose$AMT[dose_row] <- 1e5

  ascending <- rich
  level <- c(1, 3, 10, 30, 100, 300)[(ascending$ID - 1) %/% 5 + 1]
  ascending$DV <- signif(ascending$DV * level / 100, 4)
  ascending$AMT <- ifelse(ascending$EVID == 1, level, 0)

  no_dose <- rich[!(rich$ID == 14 & rich$EVID == 1), ]
  rownames(no_dose) <- NULL

  no_result <- rich
  lost <- no_result$ID == 20 & no_result$EVID == 0
  no_result$MDV[lost] <- 1
  no_result$DV[lost] <- NA

  addl <- bench_addl()
  no_interval <- addl
  interval_row <- bench_row(addl, 2, 0, evid = 1)
  no_interval$II[interval_row] <- 0

  addl_on_sample <- addl
  addl_row <- bench_row(addl, 9, 4)
  addl_on_sample$ADDL[addl_row] <- 6
  addl_on_sample$II[addl_row] <- 24

  infusion <- bench_infusion()
  placeholder <- infusion
  rate_row <- bench_row(infusion, 4, 0, evid = 1)
  placeholder$RATE[rate_row] <- -99

  disagree <- infusion
  duration_row <- bench_row(infusion, 6, 0, evid = 1)
  disagree$DUR[duration_row] <- 4

  modelled <- infusion[names(infusion) != "DUR"]
  modelled$RATE[modelled$EVID == 1] <- -2

  steady <- bench_steady()
  ss_on_sample <- steady
  ss_row <- bench_row(steady, 3, 2)
  ss_on_sample$SS[ss_row] <- 1

  superposed <- bench_multidose()
  superposed$SS <- 0
  superposed$II <- 0
  second <- superposed$EVID == 1 & superposed$TIME == 24
  superposed$SS[second] <- 2
  superposed$II[second] <- 24

  list(
    bench_case(
      "zero-dose", "CORE-DOSE-001", "Dose of zero",
      "The dose record of subject 3 has an amount of zero.",
      zero_dose,
      flag = "CORE-DOSE-001",
      rows = list("CORE-DOSE-001" = zero_row),
      subject = 3, changed = zero_row
    ),
    bench_case(
      "amount-on-observation", "CORE-DOSE-001", "Amount on an observation",
      "The 1-hour sample of subject 5 carries a dose amount of 100.",
      amount_on_sample,
      flag = "CORE-DOSE-001",
      rows = list("CORE-DOSE-001" = sample_row),
      subject = 5, changed = sample_row
    ),
    bench_case(
      "dose-unit-error", "CORE-DOSE-002", "Dose 1000 times too high",
      paste(
        "The third dose of subject 7 is 100000 instead of 100, as when",
        "micrograms are entered for milligrams. Samples taken after that",
        "dose are flagged with it: per unit of dose they are far too low."
      ),
      unit_dose,
      flag = c("CORE-DOSE-002", "CORE-OBS-005"),
      rows = list("CORE-DOSE-002" = dose_row),
      subjects = list("CORE-OBS-005" = 7),
      subject = 7, changed = dose_row
    ),
    bench_case(
      "loading-dose", "CORE-DOSE-002", "Loading dose",
      "Every subject starts on a loading dose ten times the later doses.",
      loading,
      subject = 1, changed = which(loading$AMT == 1000)
    ),
    bench_case(
      "ascending-doses", "CORE-DOSE-002", "Single ascending doses",
      paste(
        "Six cohorts of five subjects, from 1 to 300: a 300-fold range of",
        "doses, with concentrations in proportion."
      ),
      ascending,
      watch = c("CORE-DOSE-002", "CORE-OBS-005")
    ),
    bench_case(
      "no-dose-record", "CORE-DOSE-003", "Subject without a dose record",
      "Subject 14 has concentrations and no dose record.",
      no_dose,
      flag = "CORE-DOSE-003", subjects = list("CORE-DOSE-003" = 14),
      subject = 14
    ),
    bench_case(
      "no-quantifiable-sample", "CORE-DOSE-004",
      "Dosed subject without a concentration",
      paste(
        "Every sample of subject 20 is missing. The subject is flagged",
        "twice: dosed without a quantifiable observation, and fewer",
        "quantifiable records than the minimum."
      ),
      no_result,
      flag = c("CORE-DOSE-004", "CORE-OBS-006"),
      subjects = list("CORE-DOSE-004" = 20, "CORE-OBS-006" = 20),
      subject = 20, changed = which(lost)
    ),
    bench_case(
      "additional-doses", "CORE-DOSE-005", "Additional doses",
      paste(
        "One dose record per subject stands for a week of daily doses:",
        "ADDL 6 with II 24."
      ),
      addl,
      subject = 1, changed = which(addl$EVID == 1)
    ),
    bench_case(
      "addl-without-interval", "CORE-DOSE-005",
      "Additional doses without an interval",
      "The dose record of subject 2 has ADDL 6 and II 0.",
      no_interval,
      flag = "CORE-DOSE-005",
      rows = list("CORE-DOSE-005" = interval_row),
      subject = 2, changed = interval_row
    ),
    bench_case(
      "addl-on-observation", "CORE-DOSE-005",
      "Additional doses on an observation",
      "The 4-hour sample of subject 9 carries ADDL 6 and II 24.",
      addl_on_sample,
      flag = "CORE-DOSE-005",
      rows = list("CORE-DOSE-005" = addl_row),
      subject = 9, changed = addl_row
    ),
    bench_case(
      "rate-placeholder", "CORE-DOSE-006", "Missing-value code in RATE",
      paste(
        "The infusion of subject 4 has RATE -99, a code for a missing",
        "value. NONMEM knows only -1 and -2 as negative rates."
      ),
      placeholder,
      flag = "CORE-DOSE-006",
      rows = list("CORE-DOSE-006" = rate_row),
      subject = 4, changed = rate_row
    ),
    bench_case(
      "rate-duration-disagree", "CORE-DOSE-006",
      "Amount, rate, and duration disagree",
      paste(
        "The infusion of subject 6 has AMT 100 and RATE 50, which is two",
        "hours, and DUR 4."
      ),
      disagree,
      flag = "CORE-DOSE-006",
      rows = list("CORE-DOSE-006" = duration_row),
      subject = 6, changed = duration_row
    ),
    bench_case(
      "modelled-duration", "CORE-DOSE-006", "Duration estimated by the model",
      paste(
        "Every dose has RATE -2, which tells NONMEM to take the duration",
        "from the model. The dataset has no DUR column."
      ),
      modelled,
      subject = 1, changed = which(modelled$EVID == 1)
    ),
    bench_case(
      "ss-on-observation", "CORE-DOSE-007", "Steady state on an observation",
      "The 2-hour sample of subject 3 has SS 1.",
      ss_on_sample,
      flag = "CORE-DOSE-007",
      rows = list("CORE-DOSE-007" = ss_row),
      subject = 3, changed = ss_row
    ),
    bench_case(
      "steady-state-doses", "CORE-DOSE-007", "Doses at steady state",
      "Every dose record has SS 1 and II 24.",
      bench_steady(),
      subject = 1, changed = which(steady$EVID == 1)
    ),
    bench_case(
      "ss-superposition", "CORE-DOSE-007", "Steady-state dose with SS 2",
      paste(
        "The second dose of every subject has SS 2 and II 24: a",
        "steady-state dose added to what is already in the compartments.",
        "NONMEM accepts SS 2."
      ),
      superposed,
      subject = 1, changed = which(second)
    )
  )
}

cases_observations <- function() {
  rich <- bench_rich()

  no_value <- rich
  value_row <- bench_row(rich, 7, 8)
  no_value$DV[value_row] <- NA

  value_on_dose <- rich
  dose_row <- bench_row(rich, 16, 0, evid = 1)
  value_on_dose$DV[dose_row] <- 5.2

  not_done <- no_value
  not_done$MDV[value_row] <- 1

  invalid_mdv <- rich
  invalid_mdv$MDV[value_row] <- 77

  blq <- bench_blq()
  marked_high <- blq
  marked_row <- bench_row(blq, 5, 96)
  marked_high$BLQ[marked_row] <- 1

  unmarked <- blq
  unmarked_row <- bench_row(blq, 8, 168)
  unmarked$BLQ[unmarked_row] <- 0
  unmarked$MDV[unmarked_row] <- 0
  unmarked$DV[unmarked_row] <- 0.004

  gap_in_profile <- blq
  gap_row <- bench_row(blq, 9, 8)
  gap_in_profile$BLQ[gap_row] <- 1
  gap_in_profile$MDV[gap_row] <- 1
  gap_in_profile$DV[gap_row] <- NA

  trough <- bench_multidose()
  trough$TIME[trough$EVID == 0 & trough$TIME == 24] <- 23.5
  trough <- trough[order(trough$ID, trough$TIME, -trough$EVID), ]
  rownames(trough) <- NULL
  trough$LLOQ <- 0.01
  below <- trough$EVID == 0 & trough$DV < trough$LLOQ
  trough$BLQ <- as.integer(below)
  trough$MDV[below] <- 1
  trough$DV[below] <- NA
  trough_row <- bench_row(trough, 6, 23.5)
  trough$BLQ[trough_row] <- 1
  trough$MDV[trough_row] <- 1
  trough$DV[trough_row] <- NA

  before <- function(dv, mdv) {
    data <- rbind(
      data.frame(
        ID = unique(rich$ID), TIME = -0.25, EVID = 0, MDV = mdv, DV = dv,
        AMT = 0, WT = 60 + unique(rich$ID)
      ),
      rich
    )
    data <- data[order(data$ID, data$TIME), ]
    rownames(data) <- NULL
    data
  }
  carryover <- before(0.02, 0)
  high_predose <- carryover
  predose_row <- bench_row(high_predose, 12, -0.25)
  high_predose$DV[predose_row] <- 2

  nominal <- bench_nominal()
  unit_conc <- rich
  conc_row <- bench_row(rich, 7, 4)
  unit_conc$DV[conc_row] <- unit_conc$DV[conc_row] * 1000

  tenfold <- nominal
  tenfold_row <- which(nominal$ID == 7 & nominal$NTIME == 4)
  tenfold$DV[tenfold_row] <- tenfold$DV[tenfold_row] * 10

  cohorts <- nominal
  high <- cohorts$ID > 15
  cohorts$DV[high] <- signif(cohorts$DV[high] * 3, 4)
  cohorts$AMT[high & cohorts$EVID == 1] <- 300

  second_sample <- rich$TIME == 12 & rich$ID %% 2 == 0
  sparse <- rich[rich$EVID == 1 | rich$TIME == 4 | second_sample, ]
  rownames(sparse) <- NULL

  one_sample <- rich[!(rich$ID == 5 & rich$EVID == 0 & rich$TIME != 4), ]
  rownames(one_sample) <- NULL

  list(
    bench_case(
      "invalid-mdv", "CORE-OBS-001", "Unknown MDV code",
      paste(
        "The 8-hour sample of subject 7 has a measured concentration,",
        "but MDV contains the unmapped source code 77."
      ),
      invalid_mdv,
      flag = "CORE-OBS-001", rows = list("CORE-OBS-001" = value_row),
      subject = 7, changed = value_row
    ),
    bench_case(
      "observation-without-value", "CORE-OBS-001",
      "Observation without a value",
      paste(
        "The 8-hour record of subject 7 has MDV 0 and no concentration.",
        "NONMEM would read the blank as a concentration of zero."
      ),
      no_value,
      flag = "CORE-OBS-001",
      rows = list("CORE-OBS-001" = value_row),
      subject = 7, changed = value_row
    ),
    bench_case(
      "value-on-dose", "CORE-OBS-001", "Concentration on a dose record",
      "The dose record of subject 16 carries a DV of 5.2.",
      value_on_dose,
      flag = "CORE-OBS-001",
      rows = list("CORE-OBS-001" = dose_row),
      subject = 16, changed = dose_row
    ),
    bench_case(
      "sample-not-done", "CORE-OBS-001", "Missing sample, marked as missing",
      "The 8-hour sample of subject 7 was not taken: no DV, and MDV 1.",
      not_done,
      subject = 7, changed = value_row
    ),
    bench_case(
      "blq-above-lloq", "CORE-OBS-002", "Marked BLQ with a value above LLOQ",
      paste(
        "The 96-hour record of subject 5 is marked as below the limit of",
        "quantification of 0.01 and has a concentration of 0.08."
      ),
      marked_high,
      flag = "CORE-OBS-002",
      rows = list("CORE-OBS-002" = marked_row),
      subject = 5, changed = marked_row
    ),
    bench_case(
      "below-lloq-unmarked", "CORE-OBS-002", "Value below LLOQ, not marked",
      paste(
        "The last concentration of subject 8 is 0.004, below the limit of",
        "quantification of 0.01, and is kept as an ordinary observation."
      ),
      unmarked,
      flag = "CORE-OBS-002",
      rows = list("CORE-OBS-002" = unmarked_row),
      subject = 8, changed = unmarked_row
    ),
    bench_case(
      "blq-at-the-end", "CORE-OBS-002", "BLQ at the end of the profile",
      paste(
        "The last sample of every subject is below the limit of",
        "quantification: marked, MDV 1, no value."
      ),
      blq,
      subject = 1, changed = which(blq$BLQ == 1),
      watch = c("CORE-OBS-002", "CORE-OBS-003")
    ),
    bench_case(
      "blq-mid-profile", "CORE-OBS-003", "BLQ in the middle of a profile",
      paste(
        "The 8-hour sample of subject 9 is below the limit of",
        "quantification, between samples of 8.5 and 5.9."
      ),
      gap_in_profile,
      flag = "CORE-OBS-003",
      rows = list("CORE-OBS-003" = gap_row),
      subject = 9, changed = gap_row
    ),
    bench_case(
      "blq-trough", "CORE-OBS-003", "BLQ trough before the next dose",
      paste(
        "The trough sample of subject 6, half an hour before the second",
        "dose, is below the limit of quantification. The samples before",
        "it and after the next dose are quantifiable."
      ),
      trough,
      subject = 6, changed = trough_row
    ),
    bench_case(
      "high-predose", "CORE-OBS-004", "High predose concentration",
      paste(
        "The predose sample of subject 12 is 2, a quarter of the peak,",
        "where the others have 0.02. It is flagged twice: against the",
        "peak of the subject, and against the other predose samples."
      ),
      high_predose,
      flag = c("CORE-OBS-004", "CORE-OBS-005"),
      rows = list(
        "CORE-OBS-004" = predose_row, "CORE-OBS-005" = predose_row
      ),
      subject = 12, changed = predose_row
    ),
    bench_case(
      "low-predose", "CORE-OBS-004", "Traces before the dose",
      paste(
        "Every subject has a predose concentration of 0.02, a fraction of",
        "a percent of the peak, as after a washout that was long enough."
      ),
      carryover,
      subject = 1, changed = which(carryover$TIME < 0)
    ),
    bench_case(
      "concentration-unit-error", "CORE-OBS-005",
      "Concentration 1000 times too high",
      paste(
        "The 4-hour concentration of subject 7 is 1000 times too high, as",
        "when ng/mL is reported for ug/mL. No nominal time."
      ),
      unit_conc,
      flag = "CORE-OBS-005",
      rows = list("CORE-OBS-005" = conc_row),
      subject = 7, changed = conc_row
    ),
    bench_case(
      "concentration-tenfold", "CORE-OBS-005",
      "Concentration ten times the others",
      paste(
        "The concentration of subject 7 at the nominal time of 4 hours is",
        "ten times that of the other subjects at that time."
      ),
      tenfold,
      flag = "CORE-OBS-005",
      rows = list("CORE-OBS-005" = tenfold_row),
      subject = 7, changed = tenfold_row
    ),
    bench_case(
      "rich-washout", "CORE-OBS-005", "Rich sampling over a long washout",
      paste(
        "A single-dose study sampled for a week, without a nominal time.",
        "The last concentrations are thousands of times lower than the",
        "peak."
      ),
      rich
    ),
    bench_case(
      "dose-cohorts", "CORE-OBS-005", "Two dose cohorts",
      paste(
        "Half of the subjects get 100 and half get 300, with",
        "concentrations three times as high."
      ),
      cohorts,
      watch = c("CORE-OBS-005", "CORE-DOSE-002")
    ),
    bench_case(
      "single-sample-subject", "CORE-OBS-006",
      "One subject with a single sample",
      "Subject 5 of a richly sampled study has one sample left.",
      one_sample,
      flag = "CORE-OBS-006", subjects = list("CORE-OBS-006" = 5),
      subject = 5
    ),
    bench_case(
      "sparse-sampling", "CORE-OBS-006", "Sparse sampling",
      paste(
        "One sample in half of the subjects and two in the others, as in",
        "routine therapeutic drug monitoring."
      ),
      sparse
    )
  )
}

cases_covariates <- function() {
  rich <- bench_rich()
  covariates <- bench_covariates()

  weighed <- rich
  later <- weighed$ID <= 8 & weighed$TIME >= 96
  weighed$WT[later] <- weighed$WT[later] + 2

  weight_typo <- rich
  typo_row <- bench_row(rich, 5, 4)
  weight_typo$WT[typo_row] <- 6.5

  sex_differs <- covariates
  other <- sex_differs$ID == 4 & sex_differs$TIME >= 24
  sex_differs$SEX[other] <- "M"
  sex_differs$SEXN[other] <- 1

  miscoded <- covariates
  code <- miscoded$ID == 9
  miscoded$SEXN[code] <- 2

  truncated <- covariates
  truncated$RACE <- substr(c(
    "WHITE", "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER",
    "BLACK OR AFRICAN AMERICAN", "AMERICAN INDIAN OR ALASKA NATIVE"
  )[truncated$ID %% 4 + 1], 1, 20)

  tall <- covariates
  tall$HT[tall$ID == 13] <- 232

  enzymes <- covariates
  enzymes$ALT <- 18 + enzymes$ID %% 10 * 3
  enzymes$ALT[enzymes$ID == 17] <- 150

  missing_code <- covariates
  missing_code$AGE[missing_code$ID == 21] <- -99

  neonates <- rich
  neonates$WT <- 0.6 + neonates$ID / 10
  neonates$AGE <- 0

  doubled <- weighed
  jump <- doubled$ID == 2 & doubled$TIME >= 96
  doubled$WT[jump] <- 128

  list(
    bench_case(
      "weight-typo", "CORE-COV-001", "Weight typed wrong on one record",
      "One record of subject 5 has a weight of 6.5 instead of 65.",
      weight_typo,
      flag = "CORE-COV-001", subjects = list("CORE-COV-001" = 5),
      subject = 5, changed = typo_row
    ),
    bench_case(
      "sex-differs", "CORE-COV-001", "Sex differs within a subject",
      paste(
        "Subject 4 is female on the first records and male from 24 hours",
        "on, as when two subjects share an identifier in a source."
      ),
      sex_differs,
      flag = "CORE-COV-001", subjects = list("CORE-COV-001" = 4),
      subject = 4, changed = which(other)
    ),
    bench_case(
      "weight-over-time", "CORE-COV-001",
      "Weight measured again during the study",
      paste(
        "In 8 of 30 subjects the weight on the last two records is 2 kg",
        "higher: it was measured again, and the dataset carries it as a",
        "time-varying covariate."
      ),
      weighed,
      subject = 1, changed = which(later),
      watch = c("CORE-COV-001", "CORE-COV-006"),
      skip = "CORE-COV-001"
    ),
    bench_case(
      "code-mismatch", "CORE-COV-002", "Label and code disagree",
      paste(
        "Subject 9 is male in SEX and has the code of a female in SEXN,",
        "so the label M maps to two codes."
      ),
      miscoded,
      flag = "CORE-COV-002", targets = list("CORE-COV-002" = "SEX/SEXN"),
      subject = 9, changed = which(code)
    ),
    bench_case(
      "typical-covariates", "CORE-COV-002", "Covariates of a typical study",
      paste(
        "Age, sex with its numeric code, race, height, and creatinine",
        "clearance, constant within each subject."
      ),
      covariates,
      subject = 1,
      watch = c("CORE-COV-002", "CORE-COV-003", "CORE-COV-004", "CORE-COV-005")
    ),
    bench_case(
      "truncated-text", "CORE-COV-003", "Text cut off at 20 characters",
      paste(
        "The race of three in four subjects ends at the 20th character:",
        "NATIVE HAWAIIAN OR O, BLACK OR AFRICAN AME, AMERICAN INDIAN OR A."
      ),
      truncated,
      flag = "CORE-COV-003", targets = list("CORE-COV-003" = "RACE"),
      subject = 1
    ),
    bench_case(
      "height-outlier", "CORE-COV-004", "Height far from the others",
      "Subject 13 is 232 cm tall where the others are 160 to 184 cm.",
      tall,
      flag = "CORE-COV-004", subjects = list("CORE-COV-004" = 13),
      subject = 13, changed = which(tall$ID == 13)
    ),
    bench_case(
      "raised-enzyme", "CORE-COV-004", "One raised liver enzyme",
      paste(
        "ALT is 18 to 45 in the study and 150 in subject 17. Laboratory",
        "values are skewed, and a value like this is not rare."
      ),
      enzymes,
      subject = 17, changed = which(enzymes$ID == 17)
    ),
    bench_case(
      "missing-value-code", "CORE-COV-005", "Missing-value code in age",
      paste(
        "The age of subject 21 is -99, a code for a missing value. It is",
        "impossible, and it is far from the other ages as well."
      ),
      missing_code,
      flag = c("CORE-COV-005", "CORE-COV-004"),
      subjects = list("CORE-COV-005" = 21, "CORE-COV-004" = 21),
      subject = 21, changed = which(missing_code$ID == 21)
    ),
    bench_case(
      "neonates", "CORE-COV-005", "Neonates",
      "Body weights of 0.7 to 3.6 kg and an age of 0 years.",
      neonates,
      subject = 1, watch = c("CORE-COV-005", "CORE-COV-004")
    ),
    bench_case(
      "weight-doubles", "CORE-COV-006", "Weight doubles between two records",
      paste(
        "Weight is measured again in 8 of 30 subjects. In subject 2 it",
        "goes from 62 to 128 kg."
      ),
      doubled,
      flag = "CORE-COV-006", subjects = list("CORE-COV-006" = 2),
      subject = 2, changed = which(jump)
    )
  )
}

cases_compartments <- function() {
  analytes <- bench_analytes()
  oral <- bench_rich()
  oral$CMT <- ifelse(oral$EVID == 1, 1, 2)

  no_compartment <- analytes
  blank <- which(analytes$ID == 3 & analytes$TIME %in% c(8, 12))
  no_compartment$CMT[blank] <- NA

  mislabelled <- analytes
  label <- which(analytes$ID == 10 & analytes$DVID == 2 & analytes$TIME >= 48)
  mislabelled$ANALYTE[label] <- "PARENT"

  units <- analytes
  metabolite <- units$DVID == 2 & units$EVID == 0
  units$DV[metabolite] <- units$DV[metabolite] * 5000

  list(
    bench_case(
      "oral-compartments", "CORE-CMP-001", "Dose and sample compartments",
      paste(
        "Oral doses enter compartment 1. All concentrations are measured",
        "in compartment 2. The baseline weight is repeated unchanged",
        "within each subject."
      ),
      oral, subject = 3, watch = c("CORE-CMP-001", "CORE-COV-001")
    ),
    bench_case(
      "missing-compartment", "CORE-CMP-001", "Compartment missing on records",
      "Four records of subject 3 have no CMT; every other record has one.",
      no_compartment,
      flag = "CORE-CMP-001",
      rows = list("CORE-CMP-001" = blank),
      subject = 3, changed = blank
    ),
    bench_case(
      "analyte-mislabelled", "CORE-CMP-002", "One DVID with two analyte names",
      paste(
        "The last metabolite records of subject 10 (DVID 2) are labelled",
        "PARENT."
      ),
      mislabelled,
      flag = "CORE-CMP-002", targets = list("CORE-CMP-002" = "2"),
      subject = 10, changed = label
    ),
    bench_case(
      "analyte-units", "CORE-CMP-003", "Analytes in different units",
      paste(
        "The metabolite is reported in units 5000 times smaller than the",
        "parent, so its values are about 1700 times higher."
      ),
      units,
      flag = "CORE-CMP-003", targets = list("CORE-CMP-003" = c("1", "2")),
      subject = 1
    )
  )
}

cases_occasions <- function() {
  restart <- bench_crossover()
  reset <- bench_crossover(evid = 4)
  second_start <- which(restart$OCC == 2 & restart$TIME == 0)

  continuous <- bench_crossover(washout = 336)
  mixed_up <- continuous
  mixed <- which(mixed_up$ID == 4)
  mixed_up$OCC[mixed] <- 3 - mixed_up$OCC[mixed]

  list(
    bench_case(
      "clock-restart", "CORE-OCC-001",
      "Clock restarts at a new occasion, no reset record",
      paste(
        "A crossover: TIME starts at zero again in the second occasion, on",
        "an ordinary dose record (EVID 1). NONMEM stops at a TIME lower",
        "than that of the record before, unless it is a reset record."
      ),
      restart,
      flag = "CORE-OCC-001",
      rows = list("CORE-OCC-001" = second_start),
      subject = 1, changed = second_start
    ),
    bench_case(
      "clock-reset", "CORE-OCC-001", "Clock restarts on a reset record",
      paste(
        "The same crossover, with a reset dose (EVID 4) opening the second",
        "occasion."
      ),
      reset,
      subject = 1, changed = second_start,
      watch = c(
        "CORE-OCC-001", "CORE-TIME-001", "CORE-TIME-002", "CORE-STRUCT-007"
      )
    ),
    bench_case(
      "continuous-time", "CORE-OCC-001", "Two occasions on one time scale",
      paste(
        "A crossover with the second occasion two weeks after the first,",
        "TIME running on."
      ),
      continuous,
      subject = 1, watch = c("CORE-OCC-001", "CORE-OBS-005")
    ),
    bench_case(
      "occasions-swapped", "CORE-OCC-001", "Occasion numbers the wrong way",
      paste(
        "In subject 4 the first two weeks are numbered occasion 2 and the",
        "rest occasion 1."
      ),
      mixed_up,
      flag = "CORE-OCC-001",
      rows = list("CORE-OCC-001" = bench_row(mixed_up, 4, 336, evid = 1)),
      subject = 4, changed = mixed
    )
  )
}

cases_pooled <- function() {
  pooled <- bench_pooled()
  second <- pooled$STUDYID == "STUDY-B"

  reused <- pooled
  reused$ID[second] <- reused$ID[second] - 15
  second_start <- which(second & reused$EVID == 1)

  labels <- pooled
  labels$SEX[second] <- ifelse(labels$SEX[second] == "M", "Male", "Female")

  pounds <- pooled
  pounds$WT[second] <- round(pounds$WT[second] * 2.2)

  units <- pooled
  units$DV[second] <- units$DV[second] * 1000

  proportional <- pooled
  proportional$AMT[second] <- proportional$AMT[second] * 3
  proportional$DV[second] <- proportional$DV[second] * 3

  list(
    bench_case(
      "ids-reused", "CORE-INT-001", "Subject numbers reused across studies",
      paste(
        "Both studies number their subjects from 1 to 15, and the pooled",
        "dataset keeps the numbers. Each ID then holds two subjects, which",
        "five other checks see as well: records in two blocks, time going",
        "back, two records and two doses at the same time, and a sex that",
        "differs."
      ),
      reused,
      flag = c(
        "CORE-INT-001", "CORE-STRUCT-005", "CORE-STRUCT-008",
        "CORE-TIME-001", "CORE-TIME-002", "CORE-COV-001"
      ),
      rows = list(
        "CORE-STRUCT-005" = seq_len(nrow(reused)),
        "CORE-STRUCT-008" = second_start,
        "CORE-TIME-001" = second_start,
        "CORE-TIME-002" = which(reused$EVID == 1)
      ),
      subjects = list("CORE-INT-001" = 1:15, "CORE-COV-001" = 1:15),
      subject = 1, changed = which(second)
    ),
    bench_case(
      "pooled-studies", "CORE-INT-001", "Two studies pooled",
      paste(
        "Two studies of 15 subjects with the same coding and units, and",
        "subject numbers that run on from one study to the next."
      ),
      pooled,
      watch = c("CORE-INT-001", "CORE-INT-002", "CORE-INT-003")
    ),
    bench_case(
      "coding-differs", "CORE-INT-002", "Sex coded differently in a study",
      paste(
        "Sex is M and F in one study and Male and Female in the other.",
        "Each numeric code then has two labels, which the code check",
        "flags as well."
      ),
      labels,
      flag = c("CORE-INT-002", "CORE-COV-002"),
      targets = list("CORE-INT-002" = "SEX", "CORE-COV-002" = "SEX/SEXN"),
      changed = which(second)
    ),
    bench_case(
      "weight-in-pounds", "CORE-INT-003", "Weight in pounds in one study",
      "Weight is in kilograms in one study and in pounds in the other.",
      pounds,
      flag = "CORE-INT-003", targets = list("CORE-INT-003" = "WT"),
      changed = which(second)
    ),
    bench_case(
      "pooled-dose-levels", "CORE-INT-003", "Different doses across studies",
      paste(
        "Study B uses a threefold higher dose than study A. The units",
        "and sampling schedule are the same, and concentrations rise",
        "in proportion to the dose."
      ),
      proportional, watch = c("CORE-INT-003", "CORE-OBS-005", "CORE-DOSE-002")
    ),
    bench_case(
      "concentration-units-by-study", "CORE-INT-003",
      "Concentrations in other units in one study",
      paste(
        "One study reports concentrations in ug/mL and the other in",
        "ng/mL, so its values are 1000 times higher at the same dose."
      ),
      units,
      flag = "CORE-INT-003", targets = list("CORE-INT-003" = "DV/AMT"),
      changed = which(second)
    )
  )
}

cases_exclusion <- function() {
  exclusion <- bench_exclusion()

  no_reason <- exclusion
  reason_row <- bench_row(exclusion, 12, 0.5)
  no_reason$EXCLRSN[reason_row] <- ""

  stray_reason <- exclusion
  stray_row <- bench_row(exclusion, 20, 1)
  stray_reason$EXCLRSN[stray_row] <- "Sample haemolysed"

  list(
    bench_case(
      "excluded-without-reason", "CORE-MR-001", "Excluded without a reason",
      "The excluded sample of subject 12 has no reason for exclusion.",
      no_reason,
      flag = "CORE-MR-001",
      rows = list("CORE-MR-001" = reason_row),
      subject = 12, changed = reason_row
    ),
    bench_case(
      "reason-without-exclusion", "CORE-MR-001",
      "Reason on a record that is not excluded",
      paste(
        "The 1-hour sample of subject 20 has a reason for exclusion and",
        "is not excluded."
      ),
      stray_reason,
      flag = "CORE-MR-001",
      rows = list("CORE-MR-001" = stray_row),
      subject = 20, changed = stray_row
    ),
    bench_case(
      "exclusions-with-reasons", "CORE-MR-001", "Exclusions with reasons",
      "Two samples are excluded, each with its reason.",
      exclusion,
      subject = 3, changed = which(exclusion$EXCL == 1)
    )
  )
}
