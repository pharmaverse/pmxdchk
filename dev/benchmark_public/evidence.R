# Targeted synthetic diagnostic: hold the question fixed, vary only the
# package's existing evidence permission. Never pass an uploaded dataset here.
source("dev/benchmark_public/corpus.R")
source(file.path(bench, "focused.R"))
root <- Sys.getenv("PMXD_BENCH_DIR")
model <- Sys.getenv("PMXD_MODEL", "Qwen3-14B-Q5_K_M")
stopifnot(
  nzchar(root), dir.exists(root), Sys.getenv("PMXD_LIVE_LOCAL") == "yes",
  model %in% c("Qwen3-4B-Q5_K_M", "Qwen3-14B-Q5_K_M")
)
file <- file.path(root, "runs", paste0("evidence-", model, ".rds"))
reason_file <- file.path(root, "runs", paste0("reasons-", model, ".rds"))
stopifnot(!file.exists(reason_file))

# Map only fixed categories. Never send data-derived free text to a model.
branch <- function(f, id) {
  d <- attr(f, "results")[[id]]$flagged_records
  if (id == "CORE-DOSE-007") {
    if (all(!d$SS %in% 0:3)) {
      return("SS_outside_allowed_codes")
    }
    if (all(d$SS == 1 & d$II == 0 & d$AMT > 0)) {
      return("SS_requires_positive_II")
    }
  }
  if (id == "CORE-DOSE-006") {
    if (all(d$issue == "AMT / RATE differs from DUR")) {
      return("AMT_RATE_DUR_mismatch")
    }
    if (all(d$issue == "negative RATE other than -1 or -2")) {
      return("invalid_negative_RATE")
    }
  }
  if (id == "CORE-STRUCT-005") {
    if (all(d$duplicate_type == "exact duplicate row")) {
      return("exact_duplicate_rows")
    }
    if (all(d$duplicate_type == "same key, different values")) {
      return("same_key_different_values")
    }
  }
  stop("Unsupported fixture.")
}
probe <- function() {
  provider <- pmxdchk.ai::ai_custom(
    model, "http://127.0.0.1:4912/v1/chat/completions",
    max_scope = "subject",
    api_key = readLines(file.path(root, "runs", "token.txt"), warn = FALSE),
    strict = TRUE, timeout = 120
  )
  x <- data.frame(
    ID = 987654321, USUBJID = "internal-marker-ID", NOTE = "internal-marker-note",
    EVID = c(1, rep(0, 5)), MDV = c(1, rep(0, 5)), TIME = 0:5,
    AMT = c(100, rep(0, 5)), DV = c(NA, 3, 4, 2, 1, 0.4),
    RATE = 0, DUR = 0, SS = 0, ADDL = 0, II = 0, BLQ = 0, LLOQ = 0.1,
    CMT = c(1, rep(2, 5)), WT = 65
  )
  ns <- asNamespace("pmxdchk.ai")
  tests <- getFromNamespace("benchmark_cases", "pmxdchk.ai")(x)[c(4, 8, 10)]
  stopifnot(identical(
    vapply(tests, "[[", character(1), "id"),
    c("CORE-DOSE-007", "CORE-DOSE-006", "CORE-STRUCT-005")
  ))
  trace("chat_body", where = ns, print = FALSE, tracer = quote({
    instructions <- sub(
      "No row values or subject identifiers were supplied.",
      paste(
        "When numeric records are supplied use their values to identify",
        "the supported branch. Otherwise describe ambiguity. No subject",
        "identifiers have been supplied."
      ),
      .GlobalEnv$focus(instructions, schema),
      fixed = TRUE
    )
  }))
  on.exit(untrace("chat_body", where = ns))
  rows <- list()
  if (!file.exists(file)) {
    for (case in tests) {
      f <- pmxdchk::run_nmpk_checks(case$data)
      for (scope in c("summary", "flagged", "subject")) {
        subject <- if (scope == "subject") as.character(x$ID[1])
        e <- pmxdchk.ai::build_ai_evidence(f, case$id, scope, subject)
        stopifnot(!grepl("internal-marker|987654321", jsonlite::toJSON(e, auto_unbox = TRUE)))
        answer <- tryCatch(
          pmxdchk.ai::ai_review(f, provider, case$id,
            scope = scope,
            subject = subject, confirm = TRUE
          ),
          error = function(e) NULL
        )
        message(case$id, " ", scope, ": ", if (is.null(answer)) "rejected" else "valid")
        rows[[length(rows) + 1L]] <- data.frame(
          model,
          check_id = case$id, scope, valid = !is.null(answer),
          explanation = if (is.null(answer)) "" else answer$explanation,
          query = if (is.null(answer)) "" else answer$draft_query
        )
      }
    }
  }
  if (length(rows)) saveRDS(do.call(rbind, rows), file)

  contrasts <- tests
  contrasts[[1]]$data$SS[1] <- 9
  contrasts[[2]]$data$RATE[1] <- -3
  contrasts[[3]]$data$DV[7] <- 2
  rows <- list()
  for (case in c(tests, contrasts)) {
    f <- pmxdchk::run_nmpk_checks(case$data)
    label <- branch(f, case$id)
    for (include in c(FALSE, TRUE)) {
      e <- pmxdchk.ai::build_ai_evidence(f, case$id)
      if (include) e$observed_rule_branch <- label
      request <- ns$review_request(provider, e, FALSE)
      body <- request$body
      body$messages[[1]]$content <- paste(
        body$messages[[1]]$content,
        "If observed_rule_branch is present, that is the only observed",
        "condition. Explain it first in words. Otherwise do not infer a",
        "specific branch from the rule definition. Do not recalculate."
      )
      stopifnot(!grepl("internal-marker|987654321", ns$json_text(body)))
      answer <- tryCatch(
        ns$send_chat(provider, body, function(x) {
          ns$validate_review(x, request$ids, FALSE)
        }),
        error = function(e) NULL
      )
      rows[[length(rows) + 1L]] <- data.frame(
        model,
        check_id = case$id, branch = label, include,
        evidence_hash = sha(body$messages[[2]]$content),
        valid = !is.null(answer),
        explanation = if (is.null(answer)) "" else answer$explanation
      )
    }
  }
  saveRDS(do.call(rbind, rows), reason_file)
}
probe()
