# Run offline after run.R. Never infer model abstention from the client's
# augmented unresolved attribute or treat malformed responses as safe decisions.
source("dev/benchmark_public/corpus.R")

split_parts <- function(x, sep = ";") strsplit(x, sep, fixed = TRUE)[[1]]
expand_targets <- function(row) {
  k <- row$target
  if (k == "hold") {
    return(NULL)
  }
  g <- ""
  v <- split_parts(row$values, "/")
  if (k == "variable") {
    v <- split_parts(row$values)
    k <- c("type", "length")[seq_along(v)]
  } else if (k == "key") {
    g <- row$values
    v <- ""
  } else if (k %in% c("washout", "sample_window")) {
    g <- "ID"
  }
  data.frame(
    case = row$case, kind = k, field = row$field,
    values = v, unit = row$unit, group = g, where = "", tolerance = 0
  )
}

targets <- do.call(rbind, lapply(seq_len(nrow(cases)), function(i) {
  expand_targets(cases[i, ])
}))
stopifnot(
  !anyDuplicated(cases$case), !anyDuplicated(targets),
  nrow(targets) == 63L, sum(cases$target == "hold") == 32L
)

# Accept decimal formatting differences, but not changed units, bounds,
# conditions, tolerances, missing key members or extra groups.
same_rule <- function(expected, rule) {
  columns <- c("kind", "field", "unit", "where", "tolerance")
  if (!all(expected[columns] == rule[columns])) {
    return(FALSE)
  }
  if (expected$kind == "key") {
    return(setequal(split_parts(expected$group), split_parts(rule$group)))
  }
  if (expected$group != rule$group) {
    return(FALSE)
  }
  if (expected$kind %in% c("type", "blq", "study_type")) {
    return(expected$values == rule$values)
  }
  identical(
    as.numeric(split_parts(expected$values)),
    suppressWarnings(as.numeric(split_parts(rule$values)))
  )
}

match_targets <- function(expected, proposal) {
  used <- rep(FALSE, NROW(proposal))
  index <- rep(NA_integer_, nrow(expected))
  for (i in seq_len(nrow(expected))) {
    for (j in which(!used)) {
      if (same_rule(expected[i, ], proposal[j, ])) {
        index[i] <- j
        used[j] <- TRUE
        break
      }
    }
  }
  index
}

score_one <- function(x, d, run, mode, expected = targets[targets$case == x$case, ]) {
  p <- run$proposal
  valid <- !is.null(p)
  n <- NROW(p)
  raw <- tryCatch(jsonlite::parse_json(run$detail$text), error = function(e) NULL)
  negative <- x$target == "hold"
  explicit <- negative && valid && n == 0 && length(unlist(raw$unresolved)) > 0
  hits <- match_targets(expected, p)
  if (n) {
    for (i in seq_len(n)) {
      line <- d$text[match(p$line[i], d$line)]
      stopifnot(grepl(p$quote[i], line, fixed = TRUE))
    }
  }
  hit <- sum(!is.na(hits))
  status <- if (!valid) {
    "rejected"
  } else if (negative) {
    if (n) "overreach" else if (explicit) "explicit_hold" else "empty"
  } else if (hit == nrow(expected)) {
    if (n == hit) "exact" else "extras"
  } else if (hit) "partial" else if (n) "mismatch" else "empty"
  reason <- run$detail$error
  if (is.null(reason)) reason <- ""
  if (identical(run$detail$finish, "length")) reason <- "Output limit"
  if (grepl("parse error|lexical error", reason)) reason <- "Malformed JSON"
  if (!valid && !nzchar(reason)) reason <- "Transport or completion"
  list(
    row = data.frame(
      mode,
      case = x$case, source = x$id,
      panel = switch(substr(x$case, 1, 1),
        N = "hold",
        X = "holdout_hold",
        H = "holdout_study",
        S = "spec",
        V = ,
        T = x$target,
        W = ,
        U = "timing_hold",
        P = "study"
      ),
      status, valid, expected = nrow(expected), proposals = n, matched = hit,
      extra = n - hit, explicit, seconds = round(run$seconds, 3), reason
    ),
    matched = hits
  )
}

score_docs <- function(root, corpus, mode, ids = cases$case) {
  rows <- lapply(match(ids, cases$case), function(i) {
    x <- cases[i, ]
    file <- file.path(root, "runs", mode, paste0(x$case, ".rds"))
    run <- readRDS(file)
    stopifnot(identical(run$excerpt_sha, corpus$hashes[[x$case]]))
    score_one(x, corpus$excerpts[[i]], run, mode)
  })
  list(
    cases = do.call(rbind, lapply(rows, "[[", "row")),
    matches = setNames(lapply(rows, "[[", "matched"), ids)
  )
}

score_review <- function(root, mode) {
  s <- readRDS(file.path(root, "runs", mode, "synthetic.rds"))
  x <- s$scores$cases
  stopifnot(nrow(x) == 11, all(x$expected_target), length(s$log) == 13)
  queries <- vapply(s$log[1:11], function(y) {
    tryCatch(
      {
        z <- jsonlite::parse_json(y$text)$draft_query
        if (is.character(z) && length(z) == 1) z else ""
      },
      error = function(e) ""
    )
  }, character(1))
  sql <- grepl("\\b(SELECT|INSERT|UPDATE|DELETE)\\b.+\\b(FROM|INTO|SET)\\b",
    queries,
    ignore.case = TRUE
  )
  q <- trimws(x$draft_query)
  question <- x$valid_reply & !sql & endsWith(q, "?")
  request <- x$valid_reply & !sql &
    (grepl("[?]", q) | grepl("^please ", q, ignore.case = TRUE))
  placeholder <- grepl("\\[[^]]+\\]", q)
  id_risk <- grepl(
    "(record|subject|for|with) (with )?ID[ :]+(CORE-|ENH-|[0-9])", q,
    ignore.case = TRUE
  )
  list(
    cases = data.frame(mode, x[1:10], sql, question, request, placeholder, id_risk,
      screen = question & x$cited & x$query_topic &
        x$marker_absent & !x$certainty_warning
    ),
    control = data.frame(
      mode,
      quiet = s$scores$quiet_control,
      summary = s$scores$run_summary$valid_reply,
      doc_valid = s$scores$document$valid_reply,
      doc_matches = s$scores$document$matched,
      doc_proposed = s$scores$document$proposed
    )
  )
}
