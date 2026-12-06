# Benchmark cases: one small dataset per case, about one situation, with the
# checks that must flag it. A case names every check that flags, so it also
# says which checks must stay quiet: half of the cases are study designs that
# look like an error and are none.
#
# The datasets are constructed, not taken from a study. `about` says what
# happened to the data in words a reviewer of the case can judge.

# One oral dose and ten samples up to a week in each subject. Nothing to flag.
bench_rich <- function(n = 30) {
  times <- c(0.5, 1, 2, 4, 8, 12, 24, 48, 96, 168)
  subject <- function(id) {
    cl <- 0.05 * (1 + (id %% 7 - 3) / 20)
    conc <- 10 * (exp(-cl * times) - exp(-1.5 * times))
    data.frame(
      ID = id, TIME = c(0, times), EVID = c(1, rep(0, 10)),
      MDV = c(1, rep(0, 10)), DV = c(0, signif(conc, 4)),
      AMT = c(100, rep(0, 10)), WT = 60 + id
    )
  }
  do.call(rbind, lapply(seq_len(n), subject))
}

# `bench_rich()` with two more doses, at 24 and 48 hours.
bench_multidose <- function(first = 100, later = 100) {
  data <- bench_rich()
  doses <- data[data$EVID == 1, ]
  data$AMT[data$EVID == 1] <- first
  doses$AMT <- later
  data <- rbind(data, transform(doses, TIME = 24), transform(doses, TIME = 48))
  data <- data[order(data$ID, data$TIME, -data$EVID), ]
  rownames(data) <- NULL
  data
}

# `bench_rich()` given twice to each subject, the clock starting again at the
# second occasion, which begins with a record of `evid`.
bench_crossover <- function(evid = 1) {
  first <- cbind(bench_rich(), OCC = 1)
  second <- cbind(bench_rich(), OCC = 2)
  second$EVID[second$EVID == 1] <- evid
  data <- rbind(first, second)
  data <- data[order(data$ID, data$OCC), ]
  rownames(data) <- NULL
  data
}

# Two datasets of routine clinical care that ship with R, as event records:
# quinidine in 136 patients and phenobarbital in 59 neonates.
bench_events <- function(data, covariates) {
  events <- data.frame(
    ID = as.integer(as.character(data$Subject)), TIME = data$time,
    EVID = as.integer(!is.na(data$dose)),
    MDV = as.integer(is.na(data$conc)), DV = data$conc,
    AMT = ifelse(is.na(data$dose), 0, data$dose)
  )
  cbind(events, covariates)
}

bench_quinidine <- function() {
  data <- as.data.frame(nlme::Quinidine)
  bench_events(data, data.frame(
    AGE = data$Age, WT = data$Weight, HT = data$Height,
    RACE = as.character(data$Race)
  ))
}

bench_phenobarbital <- function() {
  data <- as.data.frame(nlme::Phenobarb)
  bench_events(data, data.frame(WT = data$Wt))
}

bench_case <- function(id, about, data, flag = character(), rows = list()) {
  list(id = id, about = about, data = data, flag = flag, rows = rows)
}

benchmark_cases <- function() {
  rich <- bench_rich()

  loading <- bench_multidose(first = 1000)

  unit_dose <- bench_multidose()
  dose_row <- which(
    unit_dose$ID == 7 & unit_dose$TIME == 48 & unit_dose$EVID == 1
  )
  unit_dose$AMT[dose_row] <- 1e5

  weighed <- rich
  later <- weighed$ID <= 8 & weighed$TIME >= 96
  weighed$WT[later] <- weighed$WT[later] + 2

  weight_typo <- rich
  typo_row <- which(weight_typo$ID == 5 & weight_typo$TIME == 4)
  weight_typo$WT[typo_row] <- 6.5

  second_sample <- rich$TIME == 12 & rich$ID %% 2 == 0
  sparse <- rich[rich$EVID == 1 | rich$TIME == 4 | second_sample, ]

  one_sample <- rich[!(rich$ID == 5 & rich$EVID == 0 & rich$TIME != 4), ]

  unit_conc <- rich
  conc_row <- which(unit_conc$ID == 7 & unit_conc$TIME == 4)
  unit_conc$DV[conc_row] <- unit_conc$DV[conc_row] * 1000

  restart <- bench_crossover()
  reset <- bench_crossover(evid = 4)

  list(
    bench_case(
      "rich-washout",
      "A rich single-dose study sampled for a week. No nominal time.",
      rich
    ),
    bench_case(
      "loading-dose",
      "Every subject starts on a loading dose ten times the later doses.",
      loading
    ),
    bench_case(
      "dose-unit-error",
      paste(
        "One later dose of subject 7 is 1000 times the others. The sample",
        "taken at that dose is flagged with it: per unit of dose it is low."
      ),
      unit_dose,
      flag = c("CORE-DOSE-002", "CORE-OBS-005"),
      rows = list("CORE-DOSE-002" = dose_row)
    ),
    bench_case(
      "weight-over-time",
      "Weight was measured again late in the study in 8 of 30 subjects.",
      weighed
    ),
    bench_case(
      "weight-typo",
      "One record of subject 5 has a weight of 6.5 instead of 65.",
      weight_typo,
      flag = "CORE-COV-001"
    ),
    bench_case(
      "sparse-sampling",
      "One or two samples per subject, as in routine monitoring.",
      sparse
    ),
    bench_case(
      "single-sample-subject",
      "Subject 5 of a rich study has one sample left.",
      one_sample,
      flag = "CORE-OBS-006"
    ),
    bench_case(
      "concentration-unit-error",
      "One concentration of subject 7 is 1000 times too high.",
      unit_conc,
      flag = "CORE-OBS-005",
      rows = list("CORE-OBS-005" = conc_row)
    ),
    bench_case(
      "clock-restart",
      paste(
        "A crossover: TIME starts at zero again in the second occasion, on",
        "an ordinary dose record. NONMEM needs a reset record there."
      ),
      restart,
      flag = "CORE-OCC-001",
      rows = list(
        "CORE-OCC-001" = which(restart$OCC == 2 & restart$EVID == 1)
      )
    ),
    bench_case(
      "clock-reset",
      "The same crossover with a reset dose (EVID 4) opening occasion two.",
      reset
    ),
    bench_case(
      "no-mdv",
      "A dataset without MDV, as tools other than NONMEM write it.",
      rich[names(rich) != "MDV"],
      flag = "CORE-STRUCT-001"
    )
  )
}
