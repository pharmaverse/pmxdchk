# Exploratory lexical retrieval across entire holdout protocols. The only
# selection input is the ten document IDs, never the annotation rows or pages.
retrieve <- function(docs) {
  selected <- list()
  for (id in names(docs)) {
    d <- docs[[id]]
    text <- tolower(gsub("[[:space:]]+", " ", d$text))
    has <- function(pattern) grepl(pattern, text, perl = TRUE)
    numeric <- has("[0-9]")
    age <- numeric & has("\\byears?\\b") & has("\\b(age|aged|years? of age|years? old|male|female|adult|participant)\\b")
    bmi <- numeric & has("\\b(bmi|body[ -]mass index)\\b")
    dose <- has("[0-9][0-9.]*[ -]*mg\\b") & has("\\bdos(e|ed|ing|es|age)\\b")
    common <- has("\\b(inclusive|screening|eligib\\w*|inclusion)\\b") +
      has("([0-9] +to +[0-9]|between|\\x{2265}|\\x{2264})")
    score <- list(
      age = ifelse(age, 1 + common, 0),
      bmi = ifelse(bmi, 1 + common + has("kg"), 0),
      dose = ifelse(dose, 1 + has("single") + 2 * has("will (receive|be given)") +
        has("administered|day 1"), 0)
    )
    rows <- unique(unlist(lapply(score, function(s) {
      candidates <- which(s > 0 & !has("@|fax|telephone|contact|https?://"))
      head(candidates[order(-s[candidates], candidates)], 3L)
    })))
    for (row in rows) {
      # Expand by one line for an unfinished sentence on the same page.
      ix <- row
      if (row < nrow(d) && d$location[row] == d$location[row + 1L] &&
        !grepl("[.;:]$", text[row]) && nzchar(text[row + 1L]) &&
        !has("@|fax|telephone|contact|https?://")[row + 1L]) {
        ix <- c(ix, row + 1L)
      }
      selected[[paste(id, row, sep = "_")]] <- d[ix, , drop = FALSE]
    }
  }
  selected
}

score_retrieval <- function(root, corpus, mode) {
  holdout <- cases[grepl("^[HX]", cases$case), ]
  seen <- character()
  detail <- lapply(names(corpus$retrieval), function(id) {
    source_id <- substr(id, 1, 11)
    doc <- corpus$retrieval[[id]]
    f <- file.path(root, "runs", mode, paste0(id, ".rds"))
    run <- readRDS(f)
    stopifnot(identical(run$excerpt_sha, corpus$retrieval_hashes[[id]]))
    p <- run$proposal
    # Count distinct parameter strings, not distinct clinical requirements.
    # Preserve every source location even for repeated parameter strings.
    unique_here <- 0
    candidates <- 0
    if (NROW(p)) {
      cols <- c("kind", "field", "values", "unit", "group", "where", "tolerance")
      codes <- vapply(seq_len(nrow(p)), function(i) {
        sha(as.character(jsonlite::toJSON(list(source_id, p[i, cols]))))
      }, character(1))
      unique_here <- length(setdiff(codes, seen))
      seen <<- union(seen, codes)
      candidates <- sum(vapply(seq_len(nrow(p)), function(i) {
        source_screen(p[i, ]) == "candidate"
      }, logical(1)))
    }
    relevant <- holdout[holdout$id == source_id, ]
    overlap <- vapply(relevant$lines, function(s) {
      any(doc$line %in% line_indices(s))
    }, logical(1))
    relevant <- relevant[overlap, ]
    matched <- character()
    overreach <- character()
    for (i in seq_len(nrow(relevant))) {
      x <- relevant[i, ]
      if (!NROW(p)) next
      q <- p[p$line %in% line_indices(x$lines), ]
      if (x$target == "hold") {
        if (NROW(q)) overreach <- c(overreach, x$case)
      } else if (any(!is.na(match_targets(expand_targets(x), q)))) {
        matched <- c(matched, x$case)
      }
    }
    data.frame(
      mode,
      candidate = id, page = doc$location[1], n_lines = nrow(doc),
      annotated = paste(relevant$case, collapse = ";"),
      valid = !is.null(p), proposals = NROW(p),
      new_parameter_sets = unique_here, support_candidates = candidates,
      hits = paste(matched, collapse = ";"),
      overreach = paste(overreach, collapse = ";"),
      seconds = round(run$seconds, 3)
    )
  })
  do.call(rbind, detail)
}
