# Benchmark cases: one small dataset per case, about one situation, with the
# checks that must flag it. A case names every check that flags, so it also
# says which checks must stay quiet: half of the cases are study designs that
# look like an error and are none.
#
# The datasets are constructed, not taken from a study. `about` says what
# happened to the data in words a reviewer of the case can judge. The
# benchmark page of the website (vignettes/articles/benchmark.Rmd) is built
# from this file.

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

# A case. `flag` names every check that must flag the dataset and `rows` the
# records a check must flag, by check. The rest is for the reviewer: `subject`
# to draw (none: all subjects), `changed` records to point out, `watch` checks
# whose message is shown, and `review`, who confirmed the case and when.
bench_case <- function(id, title, about, data, flag = character(),
                       rows = list(), subject = NULL, changed = integer(),
                       watch = flag, review = "Not reviewed") {
  list(
    id = id, title = title, about = about, data = data, flag = flag,
    rows = rows, subject = subject, changed = changed, watch = watch,
    review = review
  )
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
  second_start <- which(restart$OCC == 2 & restart$TIME == 0)

  list(
    bench_case(
      "rich-washout", "Rich sampling over a long washout",
      paste(
        "A single-dose study sampled for a week, without a nominal time.",
        "The last concentrations are thousands of times lower than the peak."
      ),
      rich,
      watch = "CORE-OBS-005"
    ),
    bench_case(
      "loading-dose", "Loading dose",
      "Every subject starts on a loading dose ten times the later doses.",
      loading,
      subject = 1, changed = which(loading$AMT == 1000),
      watch = "CORE-DOSE-002"
    ),
    bench_case(
      "dose-unit-error", "Dose 1000 times too high",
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
      "weight-over-time", "Weight measured again during the study",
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
      "weight-typo", "Weight typed wrong on one record",
      "One record of subject 5 has a weight of 6.5 instead of 65.",
      weight_typo,
      flag = "CORE-COV-001",
      subject = 5, changed = typo_row
    ),
    bench_case(
      "sparse-sampling", "Sparse sampling",
      paste(
        "One sample in half of the subjects and two in the others, as in",
        "routine therapeutic drug monitoring."
      ),
      sparse,
      watch = "CORE-OBS-006"
    ),
    bench_case(
      "single-sample-subject", "One subject with a single sample",
      "Subject 5 of a richly sampled study has one sample left.",
      one_sample,
      flag = "CORE-OBS-006",
      subject = 5
    ),
    bench_case(
      "concentration-unit-error", "Concentration 1000 times too high",
      paste(
        "The 4-hour concentration of subject 7 is 1000 times too high, as",
        "when ng/mL is reported for ug/mL."
      ),
      unit_conc,
      flag = "CORE-OBS-005",
      rows = list("CORE-OBS-005" = conc_row),
      subject = 7, changed = conc_row
    ),
    bench_case(
      "clock-restart", "Clock restarts at a new occasion, no reset record",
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
      "clock-reset", "Clock restarts on a reset record",
      paste(
        "The same crossover, with a reset dose (EVID 4) opening the second",
        "occasion."
      ),
      reset,
      subject = 1, changed = second_start,
      watch = c("CORE-OCC-001", "CORE-TIME-002")
    ),
    bench_case(
      "no-mdv", "No MDV column",
      paste(
        "A dataset without MDV, as tools other than NONMEM write it. The",
        "column is reported as missing and the other checks still run."
      ),
      rich[names(rich) != "MDV"],
      flag = "CORE-STRUCT-001",
      subject = 1
    )
  )
}

# Datasets of real studies with the flags that remain on them, each one
# something a reviewer would look at.
benchmark_real_cases <- function() {
  list(
    bench_case(
      "quinidine", "Quinidine, routine clinical data",
      paste(
        "136 patients, 1 to 11 concentrations each (Verme et al. 1992, in",
        "the nlme package). Two flags remain: one concentration a fifth of",
        "the others at that time after the dose, and the age of 7 patients,",
        "who grew a year older during follow-up. Before the rules were",
        "revised, 46 patients were flagged for sparse sampling and 34 for a",
        "weight that was measured more than once."
      ),
      bench_quinidine(),
      flag = c("CORE-OBS-005", "CORE-COV-001"),
      watch = c("CORE-OBS-005", "CORE-COV-001", "CORE-OBS-006")
    ),
    bench_case(
      "phenobarbital", "Phenobarbital in neonates",
      paste(
        "59 neonates, a loading dose and maintenance doses, 1 to 6",
        "concentrations each (Grasela and Donn 1985, in the nlme package).",
        "Two flags remain: 5 later doses the size of a loading dose, and",
        "the weight of the 2 heaviest neonates. Before the rules were",
        "revised, 17 loading doses were flagged as outliers and 9 neonates",
        "for sparse sampling."
      ),
      bench_phenobarbital(),
      flag = c("CORE-DOSE-002", "CORE-COV-004"),
      watch = c("CORE-DOSE-002", "CORE-COV-004", "CORE-OBS-006")
    )
  )
}
