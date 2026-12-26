# Run from the repository root. Only the public, hash-pinned corpus is read.
if (!l10n_info()[["UTF-8"]] && .Platform$OS.type == "windows") {
  invisible(Sys.setlocale("LC_CTYPE", "English_United States.UTF-8"))
}
if (!l10n_info()[["UTF-8"]]) stop("Run the benchmark with a UTF-8 locale.")
bench <- file.path("dev", "benchmark_public")
read_table <- function(name) {
  utils::read.csv(file.path(bench, name),
    colClasses = "character",
    na.strings = NULL, check.names = FALSE
  )
}
sources <- read_table("sources.csv")
cases <- read_table("excerpts.csv")

sha <- function(x) digest::digest(x, algo = "sha256", serialize = FALSE)
line_indices <- function(x) {
  if (grepl(":", x, fixed = TRUE)) {
    ends <- as.integer(strsplit(x, ":", fixed = TRUE)[[1]])
    return(seq.int(ends[1], ends[2]))
  }
  as.integer(strsplit(x, ";", fixed = TRUE)[[1]])
}

read_corpus <- function(directory, download = FALSE, verify = TRUE, panel = "general") {
  stopifnot(panel %in% c("general", "timing", "transfer"))
  if (panel != "general") {
    sources <- read_table(paste0(panel, "_sources.csv"))
    cases <- read_table(paste0(panel, ".csv"))
  }
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  docs <- list()
  report <- sources[c("id", "kind", "file")]
  report$bytes <- 0
  report$status <- ""
  for (i in seq_len(nrow(sources))) {
    s <- sources[i, ]
    file <- file.path(directory, s$file)
    if (!file.exists(file) && download) {
      stopifnot(startsWith(s$url, "https://"), basename(s$file) == s$file)
      utils::download.file(s$url, file, mode = "wb", quiet = TRUE)
    }
    if (!file.exists(file) ||
      digest::digest(file = file, algo = "sha256") != s$sha256) {
      stop("Missing or changed public source: ", s$id)
    }
    report$bytes[i] <- file.size(file)
    if (s$expected_import == "oversize") {
      err <- tryCatch(pmxdchk.ai::read_study_document(file), error = identity)
      stopifnot(
        file.size(file) > 10 * 1024^2, inherits(err, "error"),
        grepl("10 MB", conditionMessage(err), fixed = TRUE)
      )
      report$status[i] <- "size_limit"
      next
    }
    sheets <- if (s$kind == "spec") c("Variables", "Datasets") else "pdf"
    for (sheet in sheets) {
      docs[[paste(s$id, sheet)]] <- pmxdchk.ai::read_study_document(file, sheet)
    }
    report$status[i] <- "read"
  }

  excerpts <- setNames(vector("list", nrow(cases)), cases$case)
  for (i in seq_len(nrow(cases))) {
    x <- cases[i, ]
    is_pdf <- grepl("^[0-9]+$", x$page)
    sheet <- if (is_pdf) "pdf" else x$page
    rows <- line_indices(x$lines)
    d <- docs[[paste(x$id, sheet)]][rows, , drop = FALSE]
    stopifnot(identical(d$line, rows), !anyNA(d))
    if (is_pdf) stopifnot(all(d$location == paste("Page", x$page)))
    excerpts[[i]] <- d
  }
  hashes <- vapply(excerpts, function(d) {
    sha(enc2utf8(paste(d$text, collapse = "\n")))
  }, character(1))
  if (panel != "general") {
    if (verify) {
      pins <- read_table(paste0(panel, "_hashes.csv"))
      stopifnot(
        identical(pins$case, names(hashes)),
        identical(pins$sha256, unname(hashes))
      )
    }
    return(list(excerpts = excerpts, imports = report, hashes = hashes))
  }
  # H09 and H12 share a page. Send that page only once and score both targets.
  idx <- which(startsWith(cases$case, "H"))
  page_ids <- paste(cases$id[idx], cases$page[idx], sep = "_")
  page_map <- setNames(page_ids, cases$case[idx])
  pages <- list()
  for (i in idx[!duplicated(page_ids)]) {
    d <- docs[[paste(cases$id[i], "pdf")]]
    page <- d[d$location == paste("Page", cases$page[i]), , drop = FALSE]
    stopifnot(
      nrow(page) <= 300, sum(nchar(page$text)) <= 20000,
      !any(grepl("@", page$text, fixed = TRUE))
    )
    pages[[page_map[[cases$case[i]]]]] <- page
  }
  page_hashes <- vapply(pages, function(d) {
    sha(enc2utf8(paste(d$text, collapse = "\n")))
  }, character(1))
  source(file.path(bench, "retrieval.R"), local = TRUE)
  ids <- unique(cases$id[grepl("^[HX]", cases$case)])
  full <- setNames(docs[paste(ids, "pdf")], ids)
  retrieval <- retrieve(full)
  retrieval_hashes <- vapply(retrieval, function(d) {
    sha(enc2utf8(paste(d$text, collapse = "\n")))
  }, character(1))
  if (verify) {
    pins <- read_table("text_hashes.csv")
    if (!identical(pins$case, names(hashes)) ||
      !identical(pins$sha256, unname(hashes))) {
      stop("Excerpt drift. Check the PDF layout, encoding and reader versions.")
    }
    pins <- read_table("page_hashes.csv")
    stopifnot(
      identical(pins$page, names(page_hashes)),
      identical(pins$sha256, unname(page_hashes))
    )
    pins <- read_table("retrieval_hashes.csv")
    stopifnot(
      identical(pins$candidate, names(retrieval_hashes)),
      identical(pins$sha256, unname(retrieval_hashes))
    )
  }
  list(
    excerpts = excerpts, imports = report, hashes = hashes, pages = pages,
    page_map = page_map, page_hashes = page_hashes,
    retrieval = retrieval, retrieval_hashes = retrieval_hashes
  )
}
