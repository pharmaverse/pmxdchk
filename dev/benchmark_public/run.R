# One fresh Rscript process per pass. Never load this driver in the Shiny app.
source("dev/benchmark_public/corpus.R")
root <- Sys.getenv("PMXD_BENCH_DIR")
stopifnot(nzchar(root), dir.exists(root))
mode <- Sys.getenv("PMXD_PASS", "stock")
stopifnot(mode %in% c("stock", "clarified", "json", "focused", "dictionary", "validate", "timing", "facts"))
tag <- Sys.getenv("PMXD_TAG", mode)
panel <- Sys.getenv("PMXD_PANEL", "development")
stopifnot(panel %in% c("development", "holdout", "pages", "retrieval", "dictionary", "timing", "transfer"))
stopifnot((panel == "dictionary") == (mode == "dictionary"))
if (mode %in% c("timing", "facts")) stopifnot(panel %in% c("timing", "transfer"))
if (panel == "transfer") stopifnot(mode == "facts")
stopifnot(grepl("^[a-z0-9_-]+$", tag))
dir.create(file.path(root, "runs"), showWarnings = FALSE)
corpus <- read_corpus(file.path(root, "sources"),
  download = identical(Sys.getenv("PMXD_FETCH"), "yes"),
  panel = if (panel %in% c("timing", "transfer")) panel else "general"
)
if (mode == "validate") {
  print(corpus$imports)
  for (name in c("timing", "transfer")) {
    extra <- read_corpus(file.path(root, "sources"),
      download = identical(Sys.getenv("PMXD_FETCH"), "yes"), panel = name
    )
    print(extra$imports)
  }
  source(file.path(bench, "score.R"))
  source(file.path(bench, "spec.R"))
  print(audit_specs(file.path(root, "sources"),
    download = identical(Sys.getenv("PMXD_FETCH"), "yes")
  )$sets)
  quit(save = "no")
}
if (!identical(Sys.getenv("PMXD_LIVE_LOCAL"), "yes")) {
  stop("Explicitly authorize this local run with PMXD_LIVE_LOCAL=yes.")
}
if (mode == "clarified") source(file.path(bench, "instructions.R"))
if (mode == "focused") {
  source(file.path(bench, "focused.R"))
  clarify <- focus
}
if (mode == "dictionary") {
  source(file.path(bench, "dictionary.R"))
  clarify <- dictionary
}
if (mode == "timing") source(file.path(bench, "timing.R"))
if (mode == "facts") source(file.path(bench, "facts.R"))

# Keep diagnostics in memory and outside the checkout. Capture only model output,
# never request headers, provider objects, evidence, or credentials.
capture <- new.env(parent = emptyenv())
capture$answers <- list()
observe <- function(resp, validate) {
  item <- tryCatch(
    {
      body <- jsonlite::parse_json(rawToChar(httr2::resp_body_raw(resp)))
      text <- body$choices[[1]]$message$content
      error <- tryCatch(
        {
          validate(jsonlite::parse_json(text))
          ""
        },
        error = conditionMessage
      )
      list(
        text = text, error = error, usage = body$usage,
        finish = body$choices[[1]]$finish_reason
      )
    },
    error = function(e) list(error = "No decodable response")
  )
  capture$answers[[length(capture$answers) + 1L]] <- item
}

run_benchmark <- function() {
  key <- readLines(file.path(root, "runs", "token.txt"), warn = FALSE)
  provider <- pmxdchk.ai::ai_custom(
    Sys.getenv("PMXD_MODEL", "Qwen3-14B-Q5_K_M"),
    "http://127.0.0.1:4912/v1/chat/completions",
    api_key = key, documents = TRUE, strict = mode != "json", timeout = 120
  )
  output <- file.path(root, "runs", tag)
  if (dir.exists(output)) stop("Select a fresh output directory.")
  dir.create(output)
  ns <- asNamespace("pmxdchk.ai")
  # Instrument just this process. Do not change the response or scoring path.
  trace("chat_response",
    where = ns, print = FALSE,
    tracer = quote(.GlobalEnv$observe(resp, validate))
  )
  on.exit(untrace("chat_response", where = ns), add = TRUE)
  if (mode %in% c("clarified", "focused", "dictionary", "timing")) {
    trace("chat_body", where = ns, print = FALSE, tracer = quote({
      instructions <- .GlobalEnv$clarify(instructions, schema)
    }))
    on.exit(untrace("chat_body", where = ns), add = TRUE)
  }
  if (panel == "development") {
    synthetic <- pmxdchk.ai::benchmark_assistant(
      provider,
      confirm = TRUE, documents = TRUE
    )
    stopifnot(length(capture$answers) == 13L)
    saveRDS(
      list(scores = synthetic, log = capture$answers),
      file.path(output, "synthetic.rds")
    )
    message("Synthetic review replies: ", sum(synthetic$cases$valid_reply), "/11")
  }
  if (mode == "json") {
    return(invisible(NULL))
  }

  documents <- corpus$excerpts
  hashes <- corpus$hashes
  ids <- names(documents)
  ids <- ids[grepl("^[HX]", ids) == (panel == "holdout")]
  if (mode == "focused") ids <- ids[!startsWith(ids, "S")]
  if (mode == "dictionary") ids <- ids[startsWith(ids, "S")]
  if (panel == "pages") {
    documents <- corpus$pages
    hashes <- corpus$page_hashes
    ids <- names(documents)
  }
  if (panel == "retrieval") {
    documents <- corpus$retrieval
    hashes <- corpus$retrieval_hashes
    ids <- names(documents)
  }
  for (id in ids) {
    capture$answers <- list()
    start <- proc.time()[["elapsed"]]
    proposal <- tryCatch(
      if (mode == "facts") {
        fact_request(documents[[id]], provider)
      } else {
        pmxdchk.ai::extract_study_rules(documents[[id]], provider, confirm = TRUE)
      },
      error = function(e) NULL
    )
    seconds <- proc.time()[["elapsed"]] - start
    stopifnot(length(capture$answers) <= 1L)
    detail <- if (length(capture$answers)) {
      capture$answers[[1]]
    } else {
      list(error = "No response")
    }
    saveRDS(
      list(
        proposal = proposal, detail = detail, seconds = seconds,
        excerpt_sha = hashes[[id]]
      ),
      file.path(output, paste0(id, ".rds"))
    )
    message(
      id, ": ", if (is.null(proposal)) "rejected" else nrow(proposal),
      " (", round(seconds, 2), " s)"
    )
  }
}
run_benchmark()
