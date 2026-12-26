# Offline paired check of all original benchmark cases, including the real
# examples and demo data. Only compare shared checks, not additional columns.
source("dev/benchmark_external/inputs.R")
load_engine()

original <- new.env(parent = globalenv())
for (file in c("helper-benchmark.R", "helper-benchmark-cases.R")) {
  body <- system2("git", c("show", paste0(engine_revision, ":tests/testthat/", file)), stdout = TRUE)
  connection <- textConnection(body)
  source(connection, local = original)
  close(connection)
}
cases <- c(original$benchmark_cases(), original$benchmark_real_cases())
stopifnot(length(cases) == 99L)
fixtures <- stats::setNames(lapply(cases, "[[", "data"), vapply(cases, "[[", "", "id"))
fixtures$adppk_example <- pmxdchk::adppk_example
fixtures$adppk_corrupted <- pmxdchk::adppk_corrupted

snapshot <- function(x) {
  f <- pmxdchk::run_nmpk_checks(x)
  results <- attr(f, "results")
  lapply(results[f$check_id[f$kind == "check"]], function(r) {
    list(
      status = r$status, severity = r$severity, unit = r$unit,
      count = r$n_flagged, rows = r$flagged_records[[".rowid"]],
      subjects = r$subjects, targets = original$benchmark_targets(r)
    )
  })
}
prior <- lapply(fixtures, snapshot)
pkgload::unload("pmxdchk")
pkgload::load_all(".", quiet = TRUE, helpers = FALSE, export_all = FALSE)
differences <- lapply(names(fixtures), function(id) {
  old <- prior[[id]]
  new <- snapshot(fixtures[[id]])
  stopifnot(length(old) == 38L, length(new) == 41L, all(names(old) %in% names(new)))
  changes <- names(old)[!vapply(names(old), function(key) identical(old[[key]], new[[key]]), logical(1))]
  if (length(changes)) {
    return(data.frame(case = id, changed = changes))
  }
  NULL
})
differences <- dplyr::bind_rows(differences)
if (nrow(differences)) {
  print(differences)
  stop("Review differences before claiming compatibility.")
}
message(length(fixtures), " inputs: ", length(fixtures) * 38L, " shared check results unchanged.")
