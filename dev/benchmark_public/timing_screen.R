# Post-hoc replays only. Never convert a value, change the cited line or use
# reference labels to alter a model reply. Minute and hour are distinct.
unit_family <- function(x) {
  ifelse(x %in% c("min", "mins", "minute", "minutes"), "minute",
    ifelse(x %in% c("h", "hr", "hrs", "hour", "hours"), "hour", NA_character_)
  )
}

time_units <- function(text) {
  regmatches(text, gregexpr(
    "(?<![A-Za-z])(?:minutes?|mins?|hours?|hrs?|h)\\b", text,
    perl = TRUE
  ))[[1]]
}

screen_facts <- function(raw, doc, screen) {
  # Use the nominal unit on the cited line, excluding the printed deviation
  # where it has a separate unit. Do not select between different time scales.
  d <- paste(doc$text, collapse = " ")
  scope <- paste(
    "subgroups?|cohorts? [0-9]|loading dose|maintenance dose|interruption",
    "removed|during multiple dosing|ad libitum|percent|%|\\bPD\\b",
    "up to and including|up to [0-9]+ minutes post-dose|thereafter",
    sep = "|"
  )
  if (screen && grepl(scope, d, ignore.case = TRUE, perl = TRUE)) {
    return(NULL)
  }
  if (screen) {
    units <- vapply(raw$facts, "[[", character(1), "unit")
    stopifnot(length(unique(unit_family(units))) == 1L)
  }
  raw$facts <- lapply(raw$facts, function(f) {
    line <- doc$text[match(f$line, doc$line)]
    nominal <- sub("\u00b1.*$", "", line)
    units <- unique(time_units(nominal))
    all_units <- unique(time_units(line))
    if (!length(units)) units <- all_units
    family <- unit_family(f$unit)
    if (length(units) == 1 && unit_family(units) == family) f$unit <- units
    if (screen) {
      stopifnot(
        length(all_units) > 0L, all(unit_family(all_units) == family),
        !grepl("vital signs?|ECG|blood pressure|\\bPD\\b", line, ignore.case = TRUE)
      )
      if (f$event == "pk_draw") {
        stopifnot(grepl("\\bPK\\b|pharmacokinetic", d, ignore.case = TRUE))
      } else {
        stopifnot(grepl("infus", d, ignore.case = TRUE))
      }
    }
    f
  })
  fact_rules(raw, doc)
}

# Conservative comparator: one explicit time with its own printed deviation.
# Ignore non-PK line items before subjecting the same facts to the same screen.
lexical_time <- function(doc) {
  text <- paste(doc$text, collapse = " ")
  window <- grepl("\\bPK\\b|pharmacokinetic", text, ignore.case = TRUE)
  unit <- "(minutes?\\b|mins?\\b|hours?\\b|hrs?\\b|h\\b)"
  pattern <- paste0(
    "([0-9]+(?:\\.[0-9]+)?)\\s*", unit, "?\\s*\\(?\\s*\u00b1\\s*",
    "([0-9]+(?:\\.[0-9]+)?)\\s*\\)?\\s*", unit, "?"
  )
  facts <- list()
  for (i in seq_len(nrow(doc))) {
    line <- doc$text[i]
    if (grepl("vital sign|ECG|blood pressure|\\bPD\\b", line, ignore.case = TRUE)) next
    part <- regmatches(line, regexec(pattern, line, perl = TRUE))[[1]]
    if (!length(part)) next
    context <- paste(doc$text[max(1, i - 1):i], collapse = " ")
    is_iv <- grepl("\\binfus(ed|ion of|ion over)", context, ignore.case = TRUE) &&
      !grepl("post[ -]?infusion", line, ignore.case = TRUE)
    if (!is_iv && !window) next
    facts[[length(facts) + 1L]] <- list(
      event = if (is_iv) "iv_infusion" else "pk_draw",
      line = doc$line[i], time = as.numeric(part[2]),
      unit = if (nzchar(part[3])) part[3] else part[5],
      plus_minus = as.numeric(part[4])
    )
  }
  if (!length(facts)) {
    return(NULL)
  }
  raw <- list(facts = facts, unresolved = list())
  tryCatch(screen_facts(raw, doc, TRUE), error = function(e) NULL)
}

replay_timing <- function(root, corpus, mode) {
  panel <- panel_cases(corpus)
  do.call(rbind, lapply(seq_len(nrow(panel)), function(i) {
    x <- panel[i, ]
    id <- x$case
    doc <- corpus$excerpts[[id]]
    t <- timing_targets(x)
    run <- readRDS(file.path(root, "runs", mode, paste0(id, ".rds")))
    stopifnot(identical(run$excerpt_sha, corpus$hashes[[id]]))
    raw <- tryCatch(jsonlite::parse_json(run$detail$text), error = function(e) NULL)
    replay <- function(screen) {
      if (!identical(run$detail$finish, "stop") || !length(raw$facts)) {
        return(NULL)
      }
      tryCatch(screen_facts(raw, doc, screen), error = function(e) NULL)
    }
    strict <- run$proposal
    aliases <- replay(FALSE)
    screened <- replay(TRUE)
    lexical <- lexical_time(doc)
    count <- function(p) sum(!is.na(time_hits(t, p, TRUE)))
    data.frame(
      mode,
      case = id, panel = x$target, expected = nrow(t),
      strict = count(strict), aliases = count(aliases), screened = count(screened),
      strict_n = NROW(strict), aliases_n = NROW(aliases), screened_n = NROW(screened),
      lexical = count(lexical), lexical_n = NROW(lexical)
    )
  }))
}
