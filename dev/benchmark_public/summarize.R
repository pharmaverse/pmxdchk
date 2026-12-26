# Offline aggregation: no patient data, model credentials or quoted excerpts.
source("dev/benchmark_public/score.R")
for (script in c("execution", "spec", "pages", "retrieval", "guard")) {
  source(file.path(bench, paste0(script, ".R")))
}
root <- Sys.getenv("PMXD_BENCH_DIR")
stopifnot(nzchar(root), dir.exists(root))
directory <- file.path(root, "sources")
corpus <- read_corpus(directory)
spec <- audit_specs(directory, download = identical(Sys.getenv("PMXD_FETCH"), "yes"))
out <- Sys.getenv("PMXD_OUTPUT", file.path(root, "results"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
emit <- function(data, name) {
  utils::write.csv(data, file.path(out, paste0(name, ".csv")),
    row.names = FALSE, na = "", fileEncoding = "UTF-8"
  )
}
bind <- function(x) do.call(rbind, x)
model <- function(mode) ifelse(endsWith(mode, "4") & !endsWith(mode, "14"), "4B", "14B")
profiles <- c("stock", "clarified", "focused")
dev <- c(profiles, paste0(profiles, "4"), "repeat14")
held <- c(
  "holdout_stock", "holdout_stock4",
  "holdout_focused", "holdout_focused4"
)
modes <- c(dev, held, "dictionary", "dictionary4")
scores <- setNames(lapply(modes, function(mode) {
  ids <- if (startsWith(mode, "holdout")) {
    "^[HX]"
  } else if (startsWith(mode, "dictionary")) {
    "^S"
  } else if (startsWith(mode, "focused") || mode == "repeat14") {
    "^[PN]"
  } else {
    "^[PNS]"
  }
  score_docs(root, corpus, mode, cases$case[grepl(ids, cases$case)])
}), modes)

docs <- bind(lapply(scores, "[[", "cases"))
docs$model <- model(docs$mode)
docs$prompt <- sub("4$", "", sub("^holdout_", "", docs$mode))
docs$prompt[docs$mode == "repeat14"] <- "focused_repeat"
stopifnot(all(docs$matched <= docs$expected), all(docs$matched <= docs$proposals))
summary <- bind(lapply(split(docs, list(docs$mode, docs$panel), drop = TRUE), function(x) {
  data.frame(
    model = x$model[1], prompt = x$prompt[1], panel = x$panel[1],
    cases = nrow(x), valid = sum(x$valid), rejected = sum(!x$valid),
    expected = sum(x$expected), matched = sum(x$matched),
    proposed = sum(x$proposals), extras = sum(x$extra),
    exact_cases = sum(x$status == "exact"),
    explicit_hold = sum(x$explicit), overreach = sum(x$status == "overreach"),
    median_seconds = round(median(x$seconds), 3)
  )
}))
summary <- summary[order(summary$panel, summary$model, summary$prompt), ]
emit(summary, "panels")
emit(docs, "document_cases")

# Only short, structured parameters from the local public run. Avoid exporting
# model-generated free text or spreadsheet formulas.
safe_text <- function(x) {
  ifelse(grepl("^[a-zA-Z0-9 .;/=_-]{0,100}$", x) &
    !grepl("^[ ]*[=-]", x), x, "[omitted]")
}
proposals <- function(mode, id) {
  f <- file.path(root, "runs", mode, paste0(id, ".rds"))
  p <- readRDS(f)$proposal
  if (!NROW(p)) {
    return(NULL)
  }
  columns <- c("kind", "field", "values", "unit", "where", "group")
  p[columns] <- lapply(p[columns], safe_text)
  data.frame(mode, case = id, index = seq_len(nrow(p)), p[c(columns, "line", "tolerance")])
}
proposal_table <- function(panels) {
  bind(lapply(names(panels), function(m) {
    bind(lapply(panels[[m]]$cases$case, function(id) {
      x <- proposals(m, id)
      if (is.null(x)) {
        return(NULL)
      }
      x$matched <- x$index %in% panels[[m]]$matches[[id]]
      x
    }))
  }))
}
details <- proposal_table(scores)
stopifnot(nrow(details) == sum(docs$proposals), sum(details$matched) == sum(docs$matched))
emit(details, "proposals")
emit(corpus$imports, "imports")
emit(spec$sets, "dictionary_audit")
emit(spec$selected, "dictionary_targets")

source(file.path(bench, "score_timing.R"))
source(file.path(bench, "timing_screen.R"))
time_corpus <- read_corpus(directory, panel = "timing")
transfer <- read_corpus(directory, panel = "transfer")
time_profiles <- paste0("pk_", c("stock", "focused", "timing", "facts"))
time_modes <- c(time_profiles, paste0(time_profiles, "4"), "transfer14", "transfer4")
time_input <- function(m) if (startsWith(m, "transfer")) transfer else time_corpus
timed <- setNames(lapply(time_modes, function(m) {
  score_timing(root, time_input(m), m)
}), time_modes)
time_rows <- bind(lapply(timed, "[[", "cases"))
time_detail <- proposal_table(timed)
time_executions <- bind(lapply(timed, "[[", "execution"))
stopifnot(
  nrow(time_rows) == 238L, all(time_rows$supported <= time_rows$line_match),
  all(time_rows$line_match <= time_rows$matched),
  NROW(time_detail) == sum(time_rows$proposals),
  sum(time_detail$matched) == sum(time_rows$supported),
  NROW(time_executions) == sum(time_rows$expected[time_rows$complete]),
  all(time_executions$correct)
)
emit(rbind(time_corpus$imports, transfer$imports), "timing_imports")
emit(rbind(reference_boundaries(time_corpus), reference_boundaries(transfer)), "timing_boundaries")
replay <- bind(lapply(c("pk_facts", "pk_facts4", "transfer14", "transfer4"), function(m) {
  replay_timing(root, time_input(m), m)
}))
emit(replay, "timing_replay")
routes <- bind(lapply(split(replay, replay$mode), function(x) {
  hold <- x$panel == "hold"
  panel <- if (startsWith(x$mode[1], "transfer")) "transfer" else "timing"
  bind(lapply(c("lexical", "strict", "aliases", "screened"), function(method) {
    p <- x[[paste0(method, "_n")]]
    h <- x[[method]]
    data.frame(
      panel,
      model = if (method == "lexical") "R" else model(x$mode[1]),
      method, expected = sum(x$expected), matched = sum(h),
      complete = sum(!hold & h == x$expected & p == h),
      proposed = sum(p), extras = sum(p) - sum(h),
      review_cases = sum(hold), overreach = sum(hold & p > 0),
      review_proposals = sum(p[hold])
    )
  }))
}))
emit(unique(routes), "timing_routes")
emit(time_rows, "timing_cases")
emit(time_detail, "timing_proposals")
emit(time_executions, "timing_execution")
emit(bind(lapply(split(time_rows, time_rows$mode), function(x) {
  hold <- x$panel == "timing_hold"
  later <- startsWith(x$mode[1], "transfer")
  data.frame(
    panel = if (later) "transfer" else "timing", model = model(x$mode[1]),
    prompt = if (later) "facts" else sub("4$", "", sub("^pk_", "", x$mode[1])),
    expected = sum(x$expected), target_cases = sum(!hold), review_cases = sum(hold),
    windows = sum(x$supported[x$panel == "sample_window"]),
    durations = sum(x$supported[x$panel == "duration"]),
    parameters = sum(x$matched), line_match = sum(x$line_match),
    supported = sum(x$supported), complete = sum(x$complete),
    proposed = sum(x$proposals), overreach = sum(hold & x$proposals > 0),
    explicit_hold = sum(x$explicit), rejected_holds = sum(hold & !x$valid),
    replay = sum(x$individual), replay_overreach = sum(hold & x$individual_proposals > 0),
    median_seconds = round(median(x$seconds), 3)
  )
})), "timing_panels")

synth <- lapply(c(dev, "json"), function(mode) score_review(root, mode))
reviews <- bind(lapply(synth, "[[", "cases"))
reviews$model <- model(reviews$mode)
emit(reviews, "reviews")
emit(bind(lapply(synth, "[[", "control")), "controls")

primary <- setdiff(modes, "repeat14")
execution <- bind(lapply(primary, function(m) {
  exercise_matches(root, corpus, m, scores[[m]])
}))
emit(execution, "execution")
stopifnot(all(execution$correct))
focused <- grep("focused", primary, value = TRUE)
guard <- bind(lapply(focused, function(m) screen_panel(root, m, scores[[m]])))
emit(guard, "support_screen")
page <- bind(lapply(c("pages14", "pages4"), function(m) {
  score_pages(root, corpus, m)
}))
emit(page, "page_targets")
search <- bind(lapply(c("retrieve14", "retrieve4"), function(m) {
  score_retrieval(root, corpus, m)
}))
emit(search, "retrieval")
source(file.path(bench, "lexical.R"))
baseline <- score_lexical(corpus)
emit(baseline, "lexical")
emit(fallback(baseline, search), "routing")
retrieved <- bind(lapply(c("retrieve14", "retrieve4"), function(m) {
  bind(lapply(names(corpus$retrieval), function(id) proposals(m, id)))
}))
stopifnot(nrow(retrieved) == sum(search$proposals))
emit(retrieved, "retrieved_proposals")
print(summary, row.names = FALSE)
print(aggregate(cbind(
  request, placeholder, id_risk, sql, valid_reply, cited,
  query_topic, screen
) ~ mode, reviews, sum), row.names = FALSE)
print(aggregate(cbind(raw_parameters, individual, delivered) ~ mode, page, sum))
print(aggregate(cbind(valid, proposals, seconds) ~ mode, search, sum))
print(table(guard$mode, guard$decision == "candidate", guard$matched))

# The repeat uses the same model, inputs and prompt; compare text without
# exporting it. Identical errors alone are not evidence of identical answers.
paired <- cases$case[grepl("^[PN]", cases$case)]
read_run <- function(m, id) {
  readRDS(file.path(root, "runs", m, paste0(id, ".rds")))
}
# Whitelist the scored cases. No headers, user prompts or raw replies here.
usage <- function(mode, panel, id, item) {
  number <- function(x) if (length(x) == 1) as.numeric(x) else NA_real_
  data.frame(
    model = model(mode), mode, panel, id,
    finish = if (length(item$finish)) item$finish else "unavailable",
    input_tokens = number(item$usage$prompt_tokens),
    output_tokens = number(item$usage$completion_tokens),
    response_sha256 = if (is.character(item$text)) sha(enc2utf8(item$text)) else ""
  )
}
documents <- function(mode, panel, ids) {
  bind(lapply(ids, function(id) usage(mode, panel, id, read_run(mode, id)$detail)))
}
requests <- rbind(
  bind(lapply(modes, function(m) documents(m, "general", scores[[m]]$cases$case))),
  bind(lapply(time_modes, function(m) {
    documents(m, if (startsWith(m, "transfer")) "transfer" else "timing", timed[[m]]$cases$case)
  })),
  bind(lapply(c("pages14", "pages4"), function(m) documents(m, "page", names(corpus$pages)))),
  bind(lapply(c("retrieve14", "retrieve4"), function(m) {
    documents(m, "search", names(corpus$retrieval))
  })),
  bind(lapply(c(dev, "json"), function(m) {
    log <- read_run(m, "synthetic")$log
    bind(lapply(seq_along(log), function(i) usage(m, "synthetic", paste0("call_", i), log[[i]])))
  }))
)
stopifnot(nrow(requests) == 1010L, !anyDuplicated(requests[c("mode", "panel", "id")]))
emit(requests, "requests")
same_text <- vapply(paired, function(id) {
  a <- read_run("focused", id)$detail$text
  b <- read_run("repeat14", id)$detail$text
  is.character(a) && identical(a, b)
}, logical(1))
a <- read_run("focused", "synthetic")$scores$cases
b <- read_run("repeat14", "synthetic")$scores$cases
stable <- rbind(
  data.frame(
    case = paired, same_text, same_status =
      scores$focused$cases$status == scores$repeat14$cases$status
  ),
  data.frame(
    case = a$check_id, same_text = a$draft_query == b$draft_query,
    same_status = a$valid_reply == b$valid_reply
  )
)
emit(stable, "repeatability")
print(colSums(stable[-1]))

# Only synthetic explanations are retained. Never export original records,
# model replies with public document excerpts, or local request headers.
read_diagnostic <- function(which) {
  bind(lapply(c("14", "4"), function(size) {
    name <- paste0(which, "-Qwen3-", size, "B-Q5_K_M.rds")
    readRDS(file.path(root, "runs", name))
  }))
}
evidence <- read_diagnostic("evidence")
reasons <- read_diagnostic("reasons")
stopifnot(nrow(evidence) == 18, nrow(reasons) == 24)
emit(evidence, "evidence_scopes")
emit(reasons, "reason_contrasts")

# An intentionally non-executable what-if comparison on a strict, open
# interval. Do not approve these wrong proposals or run them on any dataset.
values <- c(19, 19.1, 20, 29, 29.9, 30)
boundary <- bind(lapply(c("clarified", "focused", "focused4"), function(m) {
  p <- read_run(m, "N02")$proposal
  if (NROW(p) != 1L || p$kind != "eligibility" || p$field != "BMI") {
    return(NULL)
  }
  bounds <- as.numeric(split_parts(p$values))
  data.frame(
    mode = m, BMI = values, reference_inside = values > 19 & values < 30,
    proposed_inside = values >= bounds[1] & values <= bounds[2]
  )
}))
if (!is.null(boundary)) emit(boundary, "boundary_counterexample")
