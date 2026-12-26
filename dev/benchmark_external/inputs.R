# Run from the repository root. No files are downloaded without opt-in.
root <- "dev/benchmark_external"
sources <- read.csv(file.path(root, "sources.csv"), stringsAsFactors = FALSE)
engine_revision <- "2a2fac9c35f06e616626a7c3d826e815df138a6f"
engine_hash <- "11dfa2a97dac9a69f93fc6e3cabaec8e1c703fa01cd437568757d8094b8ee399"

fingerprint <- function(path = ".") {
  files <- c("DESCRIPTION", "NAMESPACE", file.path("R", sort(list.files(file.path(path, "R"), "[.]R$"))))
  blocks <- vapply(files, function(file) {
    paste(c(file, readLines(file.path(path, file), warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  }, character(1))
  digest::digest(paste(blocks, collapse = "\n"), algo = "sha256", serialize = FALSE)
}

load_engine <- function() {
  invisible(Sys.setlocale("LC_COLLATE", "C"))
  path <- "."
  if (!identical(fingerprint(), engine_hash)) {
    # The frozen baseline is not the working tree. Never reset the user's files.
    path <- tempfile("pmxdchk-frozen-")
    dir.create(path)
    archive <- tempfile(fileext = ".zip")
    args <- c(
      "archive", "--format=zip", "-o", shQuote(archive), engine_revision,
      "DESCRIPTION", "NAMESPACE", "R", "data", "inst"
    )
    if (system2("git", args) != 0L) stop("Local history must include ", engine_revision)
    utils::unzip(archive, exdir = path)
    if (!identical(fingerprint(path), engine_hash)) stop("Frozen source checksum mismatch")
  }
  pkgload::load_all(path, quiet = TRUE, helpers = FALSE, export_all = FALSE)
}

read_source <- function(spec) {
  cache <- Sys.getenv("PMXD_EXT_DIR", file.path(tempdir(), "pmxdchk-external"))
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  file <- file.path(cache, spec$filename)
  if (!file.exists(file)) {
    if (Sys.getenv("PMXD_EXT_FETCH") != "yes") {
      stop("Missing ", spec$filename, ". See README.md for download opt-in.")
    }
    utils::download.file(spec$url, file, mode = "wb", quiet = TRUE)
  }
  if (!identical(digest::digest(file = file, algo = "sha256"), spec$sha256)) {
    stop("Source checksum mismatch: ", spec$study)
  }
  if (spec$study == "nimotuzumab") {
    box <- new.env(parent = emptyenv())
    stopifnot(identical(load(file, envir = box), "nimoData"))
    raw <- box$nimoData
  } else {
    raw <- pmxdchk:::read_nmpk_file(file)
  }
  stopifnot(is.data.frame(raw), nrow(raw) == spec$source_rows)
  raw
}

pk_events <- function(raw, spec) {
  x <- switch(spec$study,
    tobramycin = dplyr::rename(raw, DV = CP, AMT = DOSE, CRCL = CLCR),
    veralipride = dplyr::rename(raw, DV = Y),
    theophylline = dplyr::rename(raw, DV = CONC, WT = WEIGHT),
    remifentanil = raw[is.na(raw$YTYPE) | raw$YTYPE == 1, ],
    ceftolozane = dplyr::rename(raw, WT = BW, CREAT = CRE),
    nimotuzumab = dplyr::rename(raw, WT = WGT, HT = HGT),
    stop("Unknown study")
  )
  if (!"EVID" %in% names(x)) {
    stopifnot(all(is.na(x$DV) == is.finite(x$AMT)))
    x$EVID <- as.integer(is.finite(x$AMT))
  }
  if (!"MDV" %in% names(x)) {
    x$MDV <- as.integer(x$EVID != 0)
  }
  stopifnot(
    !anyNA(x$ID), length(unique(x$ID)) == spec$subjects,
    sum(x$EVID == 1) == spec$doses,
    sum(x$EVID == 0) == spec$observations,
    sum(x$EVID == 2) == spec$other_events,
    nrow(x) == spec$doses + spec$observations + spec$other_events
  )
  tibble::as_tibble(x)
}
