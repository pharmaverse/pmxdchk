# Run one local model per invocation. Each pass gets a clean R process.
source("dev/benchmark_public/corpus.R")
root <- Sys.getenv("PMXD_BENCH_DIR")
model <- Sys.getenv("PMXD_MODEL")
stopifnot(
  nzchar(root), dir.exists(root),
  model %in% c("Qwen3-14B-Q5_K_M", "Qwen3-4B-Q5_K_M"),
  Sys.getenv("PMXD_LIVE_LOCAL") == "yes"
)
is_big <- startsWith(model, "Qwen3-14")
key <- readLines(file.path(root, "runs", "token.txt"), warn = FALSE)
url <- "http://127.0.0.1:4912/v1/models"
req <- httr2::request(url) |>
  httr2::req_auth_bearer_token(key) |>
  httr2::req_options(followlocation = FALSE, proxy = "") |>
  httr2::req_timeout(10)
info <- httr2::resp_body_json(httr2::req_perform(req))
if (!model %in% vapply(info$data, "[[", character(1), "id")) {
  stop("The local model alias does not match PMXD_MODEL.")
}

run <- function(prompt, panel = "development", tag = NULL) {
  if (is.null(tag)) {
    tag <- if (panel %in% c("pages", "retrieval")) {
      paste0(if (panel == "pages") "pages" else "retrieve", if (is_big) "14" else "4")
    } else {
      paste0(if (panel == "holdout") "holdout_", prompt, if (!is_big) "4")
    }
  }
  message("Starting ", tag)
  Sys.setenv(PMXD_PASS = prompt, PMXD_PANEL = panel, PMXD_TAG = tag)
  invoke("run.R")
}
invoke <- function(script) {
  bin <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  status <- system2(
    file.path(R.home("bin"), bin),
    c("--vanilla", shQuote(file.path(bench, script)))
  )
  if (status != 0) stop("Benchmark pass failed: ", script)
}
for (prompt in c("stock", "clarified", "focused")) run(prompt)
run("dictionary", "dictionary")
for (prompt in c("stock", "focused")) run(prompt, "holdout")
for (prompt in c("stock", "focused", "timing", "facts")) {
  run(prompt, "timing", paste0("pk_", prompt, if (!is_big) "4"))
}
run("facts", "transfer", if (is_big) "transfer14" else "transfer4")
run("focused", "pages")
run("focused", "retrieval")
if (is_big) {
  run("focused", tag = "repeat14")
  run("json")
}
invoke("evidence.R")
