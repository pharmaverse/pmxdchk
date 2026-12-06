# The benchmark cases, by the domain of the check they are about. The
# datasets come from the builders in helper-benchmark.R; each case changes
# one thing in one of them.

benchmark_cases <- function() {
  c(
    cases_structure(), cases_time(), cases_dosing(), cases_observations(),
    cases_covariates(), cases_compartments(), cases_occasions(),
    cases_pooled(), cases_exclusion()
  )
}

# The row of one record of a subject.
bench_row <- function(data, id, time, evid = 0) {
  which(data$ID == id & data$TIME == time & data$EVID == evid)
}

cases_structure <- function() {
  rich <- bench_rich()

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
      flag = "CORE-STRUCT-001", subject = 1
    ),
    bench_case(
      "no-amt", "CORE-STRUCT-001", "No AMT column",
      "The dose amounts were left out when the dataset was written.",
      no_amount,
      flag = "CORE-STRUCT-001", subject = 1,
      watch = c("CORE-STRUCT-001", "CORE-OBS-005")
    ),
    bench_case(
      "text-in-dv", "CORE-STRUCT-002", "Text in the concentration column",
      paste(
        "One concentration below the limit of quantification is written",
        "as the text BLQ. NONMEM cannot read it."
      ),
      text_dv,
      flag = "CORE-STRUCT-002", subject = 4, changed = text_row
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
      flag = "CORE-STRUCT-006", subject = 6,
      changed = which(no_weight$ID == 6)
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
      rows = list("CORE-TIME-002" = dose_row + 0:1),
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
      flag = "CORE-DOSE-003", subject = 14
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
      subject = 1, changed = which(second),
      gap = "Every SS other than 0 or 1 is taken as invalid."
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
      flag = "CORE-OBS-006", subject = 5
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
      flag = "CORE-COV-001", subject = 5, changed = typo_row
    ),
    bench_case(
      "sex-differs", "CORE-COV-001", "Sex differs within a subject",
      paste(
        "Subject 4 is female on the first records and male from 24 hours",
        "on, as when two subjects share an identifier in a source."
      ),
      sex_differs,
      flag = "CORE-COV-001", subject = 4, changed = which(other)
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
      watch = c("CORE-COV-001", "CORE-COV-006")
    ),
    bench_case(
      "code-mismatch", "CORE-COV-002", "Label and code disagree",
      paste(
        "Subject 9 is male in SEX and has the code of a female in SEXN,",
        "so the label M maps to two codes."
      ),
      miscoded,
      flag = "CORE-COV-002", subject = 9, changed = which(code)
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
      flag = "CORE-COV-003", subject = 1
    ),
    bench_case(
      "height-outlier", "CORE-COV-004", "Height far from the others",
      "Subject 13 is 232 cm tall where the others are 160 to 184 cm.",
      tall,
      flag = "CORE-COV-004", subject = 13, changed = which(tall$ID == 13)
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
      flag = "CORE-COV-006", subject = 2, changed = which(jump)
    )
  )
}

cases_compartments <- function() {
  analytes <- bench_analytes()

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
      flag = "CORE-CMP-002", subject = 10, changed = label
    ),
    bench_case(
      "analyte-units", "CORE-CMP-003", "Analytes in different units",
      paste(
        "The metabolite is reported in units 5000 times smaller than the",
        "parent, so its values are about 1700 times higher."
      ),
      units,
      flag = "CORE-CMP-003", subject = 1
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
      flag = "CORE-OCC-001", subject = 4, changed = mixed
    )
  )
}

cases_pooled <- function() {
  pooled <- bench_pooled()
  second <- pooled$STUDYID == "STUDY-B"

  reused <- pooled
  reused$ID[second] <- reused$ID[second] - 15

  labels <- pooled
  labels$SEX[second] <- ifelse(labels$SEX[second] == "M", "Male", "Female")

  pounds <- pooled
  pounds$WT[second] <- round(pounds$WT[second] * 2.2)

  units <- pooled
  units$DV[second] <- units$DV[second] * 1000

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
      changed = which(second)
    ),
    bench_case(
      "weight-in-pounds", "CORE-INT-003", "Weight in pounds in one study",
      "Weight is in kilograms in one study and in pounds in the other.",
      pounds,
      flag = "CORE-INT-003", changed = which(second)
    ),
    bench_case(
      "concentration-units-by-study", "CORE-INT-003",
      "Concentrations in other units in one study",
      paste(
        "One study reports concentrations in ug/mL and the other in",
        "ng/mL, so its values are 1000 times higher at the same dose."
      ),
      units,
      flag = "CORE-INT-003", changed = which(second),
      gap = paste(
        "Only covariates are compared between studies. Concentrations",
        "per unit of dose are not."
      )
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
