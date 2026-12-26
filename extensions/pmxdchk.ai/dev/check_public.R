# Run from the repository root against the pinned, previously downloaded
# public benchmark corpus. No downloads or model requests by default.
source("dev/benchmark_public/score.R")
source("dev/benchmark_public/score_timing.R")

check_public_timing <- function(directory, provider = pmxdchk.ai::ai_mock(),
                                confirm = FALSE) {
  extract <- pmxdchk.ai::extract_study_facts
  if (!identical(provider, pmxdchk.ai::ai_mock()) && !isTRUE(confirm)) {
    stop("Approve 47 model requests on public excerpts with confirm = TRUE.")
  }
  panels <- lapply(c("timing", "transfer"), function(panel) {
    docs <- read_corpus(directory, panel = panel)$excerpts
    results <- lapply(names(docs), function(id) {
      doc <- docs[[id]]
      target <- timing_targets(timing_cases[timing_cases$case == id, ])
      batch <- tryCatch(
        extract(doc, provider, confirm),
        error = function(e) NULL
      )
      p <- batch$proposals
      if (NROW(p)) {
        # Integrity check only, never run these rules on subject data.
        pmxdchk.ai::confirm_study_rules(p, seq_len(nrow(p)), "test fixture", doc)
      }
      data.frame(
        panel,
        case = id, valid = !is.null(batch), expected = nrow(target),
        matched = sum(!is.na(time_hits(target, p, TRUE))),
        proposed = NROW(p), held = sum(nzchar(batch$facts$reason)),
        overreach = if (is.null(batch)) NA else !nrow(target) && NROW(p) > 0L
      )
    })
    do.call(rbind, results)
  })
  do.call(rbind, panels)
}

check_public_specs <- function(directory) {
  reference <- read_table("pilot_data.csv")
  pinned <- function(row) {
    path <- file.path(directory, row$file)
    stopifnot(digest::digest(file = path, algo = "sha256") == row$sha256)
    path
  }
  books <- lapply(c("E2E", "PILOT"), function(id) {
    file <- pinned(sources[sources$id == id, ])
    sets <- pmxdchk.ai::parse_data_spec(file)$datasets
    do.call(rbind, lapply(sets, function(dataset) {
      batch <- pmxdchk.ai::parse_data_spec(file, dataset)
      p <- batch$proposals
      summary <- data.frame(
        dataset,
        types = sum(p$kind == "type"), lengths = sum(p$kind == "length"),
        positions = sum(p$kind == "position"), keys = sum(p$kind == "key"),
        held = nrow(batch$review), long_rows = NA_integer_, bad_keys = NA_integer_
      )
      if (id == "PILOT") {
        path <- pinned(reference[reference$file == paste0(tolower(dataset), ".xpt"), ])
        f <- pmxdchk::run_nmpk_checks(haven::read_xpt(path))
        a <- pmxdchk.ai::confirm_study_rules(
          p, seq_len(nrow(p)), "public test fixture", batch$document
        )
        r <- pmxdchk.ai::run_enhanced_checks(f, a)
        stopifnot(
          all(r$status %in% c("pass", "flag")),
          all(r$status[r$kind %in% c("type", "position")] == "pass")
        )
        details <- attr(r, "details")
        length_ids <- r$rule_id[r$kind == "length"]
        summary$long_rows <- length(unique(details$dataset_row[details$rule_id %in% length_ids]))
        summary$bad_keys <- sum(r$n_flagged[r$kind == "key"])
      }
      summary
    }))
  })
  do.call(rbind, books)
}
