# Post-hoc low-complexity comparator. No study IDs, target numbers, label
# lookups or model output are available to the parser. Single-line only.
lexical <- function(doc) {
  num <- "([0-9]+(?:\\.[0-9]+)?)"
  separator <- "\\s*(?:to|and|-|\u2013)\\s*"
  bounds <- paste0("(?:\u2265\\s*)?", num, separator, "(?:\u2264\\s*)?", num)
  extract_line <- function(i) {
    text <- doc$text[i]
    has <- function(pattern) grepl(pattern, text, ignore.case = TRUE, perl = TRUE)
    capture <- function(pattern) {
      regmatches(text, regexec(pattern, text, ignore.case = TRUE, perl = TRUE))[[1]][-1]
    }
    draft <- function(kind, field, values, unit) {
      pmxdchk.ai::propose_study_rule(
        doc, doc$line[i], kind, paste(values, collapse = ";"),
        field = field, unit = unit
      )
    }
    if (has("inclusive") || (has("\u2265") && has("\u2264"))) {
      age <- capture(paste0(bounds, "\\s+years\\b"))
      bmi <- capture(paste0(bounds, "\\s+kg/m2\\b"))
      return(rbind(
        if (length(age)) draft("eligibility", "AGE", age, "years"),
        if (length(bmi) && has("BMI|body[ -]mass index")) {
          draft("eligibility", "BMI", bmi, "kg/m2")
        }
      ))
    }
    if (has("receive a single (oral )?dose") && !has("placebo|mg/")) {
      amount <- capture(paste0("dose[^,;]*?\\b", num, "\\s+mg\\b"))
      if (length(amount)) {
        return(draft("dose", "AMT", amount, "mg"))
      }
    }
    NULL
  }
  do.call(rbind, lapply(seq_len(nrow(doc)), extract_line))
}

score_lexical <- function(corpus) {
  keys <- cases$case[!startsWith(cases$case, "S")]
  bind <- function(x) do.call(rbind, x)
  short <- bind(lapply(keys, function(id) {
    p <- lexical(corpus$excerpts[[id]])
    t <- targets[targets$case == id, ]
    matched <- sum(!is.na(match_targets(t, p)))
    data.frame(
      input = "selected", key = id, proposals = NROW(p), matched = matched,
      hits = if (matched) id else ""
    )
  }))
  search <- bind(lapply(names(corpus$retrieval), function(id) {
    d <- corpus$retrieval[[id]]
    p <- lexical(d)
    anchors <- cases[startsWith(cases$case, "H") & cases$id == substr(id, 1, 11), ]
    hits <- vapply(seq_len(nrow(anchors)), function(i) {
      if (!NROW(p)) {
        return(FALSE)
      }
      q <- p[p$line %in% line_indices(anchors$lines[i]), ]
      any(!is.na(match_targets(expand_targets(anchors[i, ]), q)))
    }, logical(1))
    data.frame(
      input = "retrieval", key = id, proposals = NROW(p), matched = sum(hits),
      hits = paste(anchors$case[hits], collapse = ";")
    )
  }))
  rbind(short, search)
}

# Offline routing simulation: select already recorded responses solely by
# whether the lexical parser returned a candidate, never by correctness.
fallback <- function(baseline, search) {
  r <- baseline[baseline$input == "retrieval", ]
  summary <- function(strategy, requests, proposals, hits) {
    data.frame(
      strategy, requests,
      proposals = sum(proposals),
      matched = length(unique(unlist(strsplit(hits, ";", fixed = TRUE))))
    )
  }
  rows <- list(summary("lexical", 0, r$proposals, r$hits))
  need <- r$proposals == 0
  for (model in unique(search$mode)) {
    ai <- search[search$mode == model, ]
    stopifnot(identical(ai$candidate, r$key))
    rows[[length(rows) + 1L]] <- summary(
      model, nrow(ai), ai$proposals, ai$hits
    )
    rows[[length(rows) + 1L]] <- summary(
      paste0("lexical_then_", model), sum(need),
      ifelse(need, ai$proposals, r$proposals),
      ifelse(need, ai$hits, r$hits)
    )
  }
  do.call(rbind, rows)
}
