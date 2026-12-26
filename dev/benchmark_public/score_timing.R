# A separate PK-focused challenge. Do not pool it with the earlier excerpts.
timing_cases <- rbind(read_table("timing.csv"), read_table("transfer.csv"))
anchors <- rbind(read_table("timing_anchors.csv"), read_table("transfer_anchors.csv"))
stopifnot(!anyDuplicated(timing_cases$case), !anyDuplicated(anchors$case))
panel_cases <- function(corpus) {
  timing_cases[match(names(corpus$excerpts), timing_cases$case), ]
}
source(file.path(bench, "facts.R"))
timing_targets <- function(x) {
  p <- expand_targets(x)
  if (is.null(p)) {
    p <- targets[FALSE, ]
    p$line <- integer()
    return(p)
  }
  p$tolerance <- as.numeric(x$tolerance)
  p$line <- line_indices(anchors$line[match(x$case, anchors$case)])
  stopifnot(all(p$line %in% line_indices(x$lines)))
  p
}

# Distinguish an exact number, a correct reference line and a complete
# source-checkable quote. None of these confirms the study context.
time_hits <- function(expected, p, check_quote = FALSE) {
  result <- rep(NA_integer_, nrow(expected))
  used <- rep(FALSE, NROW(p))
  for (i in seq_len(nrow(expected))) {
    t <- expected[i, ]
    numbers <- as.numeric(split_parts(t$values))
    if (t$tolerance > 0) numbers <- c(numbers, t$tolerance)
    for (j in which(!used)) {
      r <- p[j, ]
      if (!same_rule(t, r) || r$line != t$line) next
      if (check_quote) {
        found <- regmatches(r$quote, gregexpr("(?<![A-Za-z0-9.])[0-9]+(?:\\.[0-9]+)?",
          r$quote,
          perl = TRUE
        ))[[1]]
        if (!all(numbers %in% as.numeric(found))) next
      }
      result[i] <- j
      used[j] <- TRUE
      break
    }
  }
  result
}

# Test both limits independently of whether a model recovered the rule.
reference_boundaries <- function(corpus) {
  do.call(rbind, lapply(intersect(anchors$case, names(corpus$excerpts)), function(id) {
    t <- timing_targets(timing_cases[timing_cases$case == id, ])
    doc <- corpus$excerpts[[id]]
    do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
      r <- t[i, ]
      p <- pmxdchk.ai::propose_study_rule(
        doc, r$line, r$kind, r$values, r$field, r$unit,
        group = r$group, tolerance = r$tolerance
      )
      stopifnot(identical(time_hits(r, p, TRUE), 1L))
      a <- pmxdchk.ai::confirm_study_rules(p, 1, "synthetic reference only", doc)
      v <- as.numeric(split_parts(r$values))
      window <- r$kind == "sample_window"
      lower <- v[1] - if (window) v[2] else r$tolerance
      upper <- v[1] + if (window) v[3] else r$tolerance
      u <- setNames(r$unit, r$field)
      run <- function(value, units = u) {
        x <- fixture(r, FALSE)
        if (window) {
          x$TIME[2] <- value
        } else {
          x$AMT[1] <- x$DUR[1] <- value
        }
        f <- pmxdchk::run_nmpk_checks(x, mapping = character())
        pmxdchk.ai::run_enhanced_checks(f, a, units = units)$status
      }
      data.frame(
        case = id, field = r$field, nominal = v[1], unit = r$unit, lower, upper,
        early = run(lower - 1), at_lower = run(lower), at_upper = run(upper),
        late = run(upper + 1), no_unit = run(upper + 1, character())
      )
    }))
  }))
}

score_timing <- function(root, corpus, mode) {
  parse <- getFromNamespace("parse_extraction", "pmxdchk.ai")
  panel <- panel_cases(corpus)
  rows <- lapply(seq_len(nrow(panel)), function(i) {
    x <- panel[i, ]
    id <- x$case
    doc <- corpus$excerpts[[id]]
    run <- readRDS(file.path(root, "runs", mode, paste0(id, ".rds")))
    stopifnot(identical(run$excerpt_sha, corpus$hashes[[id]]))
    p <- run$proposal
    t <- timing_targets(x)
    score <- score_one(x, doc, run, mode, t)
    facts <- startsWith(mode, "pk_facts") || startsWith(mode, "transfer")
    raw <- tryCatch(jsonlite::parse_json(run$detail$text), error = function(e) NULL)
    raw <- if (facts) raw$facts else raw$rules
    # Replay individual rules only for complete responses.
    single <- NULL
    if (identical(run$detail$finish, "stop") && length(raw) <= 50L) {
      single <- do.call(rbind, lapply(raw, function(r) {
        tryCatch(
          if (facts) {
            fact_rules(list(facts = list(r), unresolved = list()), doc)
          } else {
            parse(list(rules = list(r), unresolved = list()), doc, "replay")
          },
          error = function(e) NULL
        )
      }))
    }
    hits <- time_hits(t, p, check_quote = TRUE)
    exact <- score$row$status == "exact" && all(!is.na(hits))
    row <- data.frame(
      score$row,
      line_match = sum(!is.na(time_hits(t, p))),
      supported = sum(!is.na(hits)), complete = exact,
      individual = sum(!is.na(time_hits(t, single, check_quote = TRUE))),
      individual_proposals = NROW(single)
    )
    executions <- if (exact) {
      do.call(rbind, lapply(seq_len(nrow(t)), function(k) {
        data.frame(mode, exercise(p, hits[k], doc, t[k, ]))
      }))
    }
    list(row = row, executions = executions, matches = hits)
  })
  list(
    cases = do.call(rbind, lapply(rows, "[[", "row")),
    execution = do.call(rbind, lapply(rows, "[[", "executions")),
    matches = setNames(lapply(rows, "[[", "matches"), panel$case)
  )
}
