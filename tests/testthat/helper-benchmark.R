# Benchmark cases: one small dataset per case, about one situation, with the
# checks that must flag it. A case names every check that flags, so it also
# says which checks must stay quiet. Some cases are study designs that look
# like an error and are none.
#
# The datasets are constructed, not taken from a study. `about` says what
# happened to the data in words a reviewer of the case can judge. The script
# dev/make_benchmark.R builds the benchmark pages of the website from this
# file.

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

# `bench_rich()` given twice to each subject. The second occasion begins with
# a record of `evid`, `washout` hours after the first: at zero the clock starts
# again.
bench_crossover <- function(evid = 1, washout = 0) {
  first <- cbind(bench_rich(), OCC = 1)
  second <- cbind(bench_rich(), OCC = 2)
  second$EVID[second$EVID == 1] <- evid
  second$TIME <- second$TIME + washout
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

# `bench_rich()` with a nominal time. The samples are taken up to two minutes
# early or late.
bench_nominal <- function() {
  data <- bench_rich()
  data$NTIME <- data$TIME
  late <- (data$ID %% 5 - 2) / 100
  data$TIME <- ifelse(data$EVID == 0, data$TIME + late, data$TIME)
  data
}

# `bench_rich()` dosed once a day for a week, written as one dose record with
# additional doses.
bench_addl <- function() {
  data <- bench_rich()
  data$ADDL <- ifelse(data$EVID == 1, 6, 0)
  data$II <- ifelse(data$EVID == 1, 24, 0)
  data
}

# `bench_rich()` dosed at steady state.
bench_steady <- function() {
  data <- bench_rich()
  data$SS <- ifelse(data$EVID == 1, 1, 0)
  data$II <- ifelse(data$EVID == 1, 24, 0)
  data
}

# `bench_rich()` given as a two-hour infusion.
bench_infusion <- function() {
  data <- bench_rich()
  data$RATE <- ifelse(data$EVID == 1, 50, 0)
  data$DUR <- ifelse(data$EVID == 1, 2, 0)
  data
}

# `bench_rich()` with a limit of quantification of 0.01: the last sample of
# every subject is below it and marked.
bench_blq <- function() {
  data <- bench_rich()
  data$LLOQ <- 0.01
  below <- data$EVID == 0 & data$DV < data$LLOQ
  data$BLQ <- as.integer(below)
  data$MDV[below] <- 1
  data$DV[below] <- NA
  data
}

# `bench_rich()` with a metabolite at a third of the parent concentration.
bench_analytes <- function() {
  parent <- cbind(bench_rich(), CMT = 2, DVID = 1, ANALYTE = "PARENT")
  parent$CMT[parent$EVID == 1] <- 1
  metabolite <- parent[parent$EVID == 0, ]
  metabolite$DV <- signif(metabolite$DV / 3, 4)
  metabolite$CMT <- 3
  metabolite$DVID <- 2
  metabolite$ANALYTE <- "METABOLITE"
  data <- rbind(parent, metabolite)
  data <- data[order(data$ID, data$TIME, -data$EVID, data$DVID), ]
  rownames(data) <- NULL
  data
}

# `bench_rich()` with the covariates of a typical study.
bench_covariates <- function() {
  data <- bench_rich()
  id <- data$ID
  data$AGE <- 30 + id
  data$SEX <- ifelse(id %% 2 == 0, "F", "M")
  data$SEXN <- ifelse(id %% 2 == 0, 2, 1)
  data$RACE <- c("WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN")[id %% 3 + 1]
  data$HT <- 160 + id %% 9 * 3
  data$CRCL <- 80 + id %% 11 * 4
  data
}

# `bench_covariates()` pooled from two studies of 15 subjects each.
bench_pooled <- function() {
  data <- bench_covariates()
  data$STUDYID <- ifelse(data$ID <= 15, "STUDY-A", "STUDY-B")
  data$USUBJID <- sprintf("%s-%03d", data$STUDYID, data$ID)
  data
}

# `bench_rich()` with an exclusion flag: the first sample of two subjects is
# excluded, with the reason.
bench_exclusion <- function() {
  data <- bench_rich()
  out <- data$ID %in% c(3, 12) & data$TIME == 0.5
  data$EXCL <- as.integer(out)
  data$EXCLRSN <- ifelse(out, "Sample haemolysed", "")
  data
}

# A case. `check` is the check of the checklist the case is about, `flag`
# names every check that must flag the dataset. `rows`, `subjects` and `targets`
# give exact sets of record numbers, subject IDs or summary targets by check,
# independently of the example subject to draw.
# `gap` says what the package does not do yet, for a case
# whose expected result it does not give. The rest is for the reviewer:
# `subject` to draw (none: all subjects), `changed` records to point out, and
# `watch` checks whose message is shown. `version` goes up by one when a case
# is reworked after a review: its earlier reviews then no longer count, and it
# is offered for review again. Watched checks must pass unless explicitly
# listed in `flag` or `skip`.
bench_case <- function(id, check, title, about, data, flag = character(),
                       rows = list(), subject = NULL, changed = integer(),
                       watch = union(check, flag), gap = NULL, version = 1,
                       skip = character(), subjects = list(),
                       targets = list(), settings = list(),
                       priority = character(),
                       evidence = list()) {
  list(
    id = id, check = check, title = title, about = about, data = data,
    flag = flag, rows = rows, subject = subject, changed = changed,
    watch = watch, gap = gap, version = version, skip = skip,
    subjects = subjects, targets = targets, settings = settings,
    priority = priority, evidence = evidence
  )
}

# A case can opt into additional review or a specific PK/PD endpoint.
run_benchmark_case <- function(case) {
  args <- c(list(data = case$data, dataset = case$id), case$settings)
  do.call(pmxdchk::run_nmpk_checks, args)
}

# Some summaries include unaffected comparison groups as context.
benchmark_targets <- function(result) {
  if (!is.null(result$subject_list) && is.null(result$summary_table)) {
    tab <- result$subject_list
    keys <- intersect(
      c("STUDYID", "ID", "OCC", "PERIOD", "n_quantifiable"), names(tab)
    )
    fields <- lapply(keys, function(key) paste0(key, "=", tab[[key]]))
    return(do.call(paste, c(fields, sep = ", ")))
  }
  tab <- result$summary_table
  if (is.null(tab)) return(character())
  for (column in intersect(c("flagged", "unexpected"), names(tab))) {
    tab <- tab[which(tab[[column]]), , drop = FALSE]
  }
  key <- intersect(c("variable", "pair", "DVID"), names(tab))
  if (!length(key)) return(character())
  unique(as.character(tab[[key[1]]]))
}

# Shared by the test suite and the published benchmark. A quiet control is
# evidence only when its watched checks actually ran, or a skip was specified.
score_benchmark <- function(case, findings) {
  results <- attr(findings, "results")
  status <- stats::setNames(findings$status, findings$check_id)
  expected <- stats::setNames(rep("pass", length(case$watch)), case$watch)
  expected[case$flag] <- "flag"
  expected[case$skip] <- "skip"
  flagged <- names(status)[status == "flag"]
  actual <- status[names(expected)]
  wrong_rows <- vapply(names(case$rows), function(id) {
    !setequal(results[[id]]$flagged_records[[".rowid"]], case$rows[[id]])
  }, logical(1))
  wrong_subjects <- vapply(names(case$subjects), function(id) {
    !setequal(results[[id]]$subjects, as.character(case$subjects[[id]]))
  }, logical(1))
  wrong_targets <- vapply(names(case$targets), function(id) {
    !setequal(benchmark_targets(results[[id]]), case$targets[[id]])
  }, logical(1))
  wrong_priority <- vapply(names(case$priority), function(id) {
    !identical(results[[id]]$severity, case$priority[[id]])
  }, logical(1))
  wrong_evidence <- vapply(names(case$evidence), function(id) {
    rows <- results[[id]]$flagged_records
    expected <- case$evidence[[id]]
    pos <- match(case$rows[[id]], rows[[".rowid"]])
    anyNA(pos) || any(vapply(names(expected), function(key) {
      !isTRUE(all.equal(rows[[key]][pos], expected[[key]]))
    }, logical(1)))
  }, logical(1))
  problems <- list(
    errors = names(status)[status == "error"],
    missed = setdiff(case$flag, flagged),
    extra = setdiff(flagged, case$flag),
    wrong_status = names(expected)[is.na(actual) | actual != expected],
    wrong_rows = names(case$rows)[wrong_rows],
    wrong_subjects = names(case$subjects)[wrong_subjects],
    wrong_targets = names(case$targets)[wrong_targets],
    wrong_priority = names(case$priority)[wrong_priority],
    wrong_evidence = names(case$evidence)[wrong_evidence]
  )
  list(
    expected = expected, flagged = flagged, problems = problems,
    as_expected = !any(lengths(problems))
  )
}

# Datasets of real studies with the flags that remain on them, each one
# something a reviewer would look at.
benchmark_real_cases <- function() {
  list(
    bench_case(
      "quinidine", "CORE-OBS-006", "Quinidine, routine clinical data",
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
      "phenobarbital", "CORE-DOSE-002", "Phenobarbital in neonates",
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
