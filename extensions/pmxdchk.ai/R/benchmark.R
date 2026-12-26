#' Benchmark the optional assistant on synthetic cases
#'
#' `r lifecycle::badge("experimental")`
#'
#' Eleven controlled changes to one synthetic profile exercise evidence,
#' count units, response format, citations, query topics and transport.
#' A clean control must not trigger a request. One additional request covers
#' run-level prioritization; optional document extraction makes one more.
#' No uploaded data or study documents are accepted. Each live run may
#' incur costs for up to 12 (with documents: 13) requests.
#'
#' @param provider [ai_mock()] or a configured [ai_ollama()] family provider.
#' @param confirm Authorize the entire synthetic benchmark for a live model.
#' @param documents Include one synthetic document. Live providers must
#'   separately allow documents.
#' @return A list with provider and model names, per-case results, a clean
#'   control, run summary, optional extraction scores and a blank manual
#'   rating table. Text screens and mock results are not clinical validation.
#'   Missing or invalid replies count as failures, not exclusions.
#' @export
#' @examples
#' out <- benchmark_assistant()
#' out$cases[, c("check_id", "unit", "valid_reply", "query_topic")]
benchmark_assistant <- function(provider = ai_mock(), confirm = FALSE,
                                documents = FALSE) {
  live <- inherits(provider, "pmxdchk_model")
  if (!one_bool(documents) || (!live && !identical(provider, ai_mock()))) {
    stop("Supply a supported provider and a logical document setting.")
  }
  if (live && (!isTRUE(confirm) || (documents && !provider$documents))) {
    stop("Set confirm = TRUE and authorize any document benchmark.")
  }
  base <- data.frame(
    ID = 987654321,
    USUBJID = "internal-marker-ID", NOTE = "internal-marker-note",
    EVID = c(1, rep(0, 5)), MDV = c(1, rep(0, 5)), TIME = 0:5,
    AMT = c(100, rep(0, 5)), DV = c(NA, 3, 4, 2, 1, 0.4),
    RATE = 0, DUR = 0, SS = 0, ADDL = 0, II = 0, BLQ = 0, LLOQ = 0.1,
    CMT = c(1, rep(2, 5)), WT = 65
  )
  cases <- benchmark_cases(base)
  run <- function(x) {
    pmxdchk::run_nmpk_checks(x, dataset = "internal-marker.csv")
  }
  clean <- run(base)
  quiet <- !any(clean$status %in% c("flag", "error")) &&
    !length(ai_review(clean, ai_mock(), task = "review_summary")$flagged)
  results <- lapply(cases, function(case) {
    benchmark_case(case, run(case$data), provider, live)
  })
  scores <- do.call(rbind, results)
  mixed <- cases[[1]]$data
  mixed$DV[3] <- NA_real_
  mixed$EVID[6] <- 9
  findings <- run(mixed)
  summary <- review_summary(findings)
  commentary <- tryCatch(
    ai_review(findings, provider, task = "review_summary", confirm = confirm),
    error = function(e) NULL
  )
  run_ids <- c("CORE-DOSE-001", "CORE-OBS-001", "CORE-STRUCT-003")
  summary$expected_present <- all(run_ids %in% summary$flagged)
  summary$valid_reply <- !is.null(commentary)
  summary$review <- commentary
  list(
    provider = if (live) provider$kind else "mock",
    model = if (live) provider$model else "offline templates",
    cases = scores, quiet_control = quiet, run_summary = summary,
    document = if (documents) benchmark_extraction(provider, live),
    manual_review = data.frame(
      check_id = scores$check_id, explanation = NA_integer_,
      uncertainty = NA_integer_, pk_impact = NA_integer_,
      verification = NA_integer_, query = NA_integer_, reviewer = "", notes = ""
    )
  )
}

#' @noRd
benchmark_cases <- function(d) {
  case <- function(id, x, topic, unit = "record", n = 1L) {
    list(id = paste0("CORE-", id), data = x, topic = topic, unit = unit, n = n)
  }
  change <- function(field, i, value) {
    d[[field]][i] <- value
    d
  }
  infusion <- change("RATE", 1, 100)
  infusion$DUR[1] <- 4
  list(
    case("DOSE-001", change("AMT", 1, 0), "amt|amount|dose"),
    case("STRUCT-003", change("EVID", 2, 8), "evid|event"),
    case("TIME-001", change("TIME", 3:4, 3:2), "order|sequence|time"),
    case("DOSE-007", change("SS", 1, 1), "steady|interval|\\bss\\b"),
    case("DOSE-005", change("ADDL", 1, 1), "addl|interval|additional"),
    case("OBS-001", change("DV", 3, NA_real_), "dv|observ|missing"),
    case("OBS-002", change("BLQ", 3, 1), "blq|lloq|limit|censor"),
    case("DOSE-006", infusion, "infus|duration|rate"),
    case("DOSE-003", d[-1, ], "exposure|administr|dose|treatment", "subject"),
    case("STRUCT-005", rbind(d, d[6, ]), "key|replicate|duplicat|join", n = 2L),
    case("COV-005", change("WT", 4, 600), "weight|measurement|unit|wt", "value")
  )
}

#' @noRd
benchmark_case <- function(case, findings, provider, live) {
  id <- case$id
  marker <- "internal-marker|987654321"
  evidence <- tryCatch(
    build_ai_evidence(findings, id), error = function(e) NULL
  )
  target <- !is.null(evidence) && identical(evidence$unit, case$unit) &&
    identical(evidence$n_flagged, case$n) && !any(findings$status == "error")
  payload <- if (live && target) {
    review_request(provider, evidence, FALSE)$body
  } else {
    evidence
  }
  clean <- !grepl(marker, json_text(payload), fixed = FALSE)
  start <- proc.time()[["elapsed"]]
  answer <- if (target && clean) {
    tryCatch(
      ai_review(findings, provider, id, confirm = live),
      error = function(e) NULL
    )
  }
  elapsed <- proc.time()[["elapsed"]] - start
  ok <- !is.null(answer)
  query <- if (ok) answer$draft_query else ""
  text <- paste(unlist(answer), collapse = " ")
  cited <- if (live) {
    id %in% answer$evidence_ids
  } else {
    grepl(id, query, fixed = TRUE)
  }
  data.frame(
    check_id = id,
    n_flagged = case$n, unit = case$unit, expected_target = target,
    valid_reply = ok, cited = ok && cited,
    query_topic = ok && grepl(case$topic, query, ignore.case = TRUE),
    marker_absent = clean && !grepl(marker, text),
    certainty_warning = ok && grepl(
      "definitely|prove[sn]|confirmed deviation|must (exclude|delete)",
      text,
      ignore.case = TRUE
    ),
    seconds = round(elapsed, 3),
    explanation = if (ok) answer$explanation else "",
    hypothesis = if (ok && live) answer$hypothesis else "",
    pk_impact = if (ok && live) answer$modeling_impact else "",
    next_step = if (ok) answer$next_step else "", draft_query = query
  )
}

#' @noRd
benchmark_extraction <- function(provider, live) {
  doc <- if (live) {
    c(
      "The only permitted dose (AMT) is 100 mg.",
      "The required dosing interval (TIME) is 24 h.",
      "The sampling time window is not specified."
    )
  } else {
    c(
      "QC | dose | AMT | 100 | mg | | | 0",
      "QC | interval | TIME | 24 | h | | ID | 0",
      "The sampling time window is not specified."
    )
  }
  p <- tryCatch(
    extract_study_rules(doc, provider, confirm = live),
    error = function(e) NULL
  )
  expected <- data.frame(
    line = 1:2, kind = c("dose", "interval"), field = c("AMT", "TIME"),
    values = c("100", "24"), unit = c("mg", "h"), where = "",
    group = c("", "ID"), tolerance = 0
  )
  hits <- if (NROW(p)) {
    sum(vctrs::vec_in(expected, p[names(expected)]))
  } else {
    0L
  }
  list(
    valid_reply = !is.null(p), matched = hits, proposed = NROW(p),
    expected = nrow(expected), precision = if (NROW(p)) hits / nrow(p) else 0,
    recall = hits / nrow(expected),
    abstained = 3 %in% attr(p, "unresolved") && !3 %in% p$line, proposals = p
  )
}
