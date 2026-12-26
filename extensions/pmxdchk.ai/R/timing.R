#' @noRd
time_scale <- function(unit) {
  ifelse(startsWith(tolower(unit), "m"), "minute", "hour")
}

#' Check the whole selection, including conditions on adjacent lines.
#' @noRd
timing_scope <- function(text, candidates) {
  text <- paste(text, collapse = " ")
  ambiguous <- paste(
    "\\b(if|unless|except|only when|thereafter|subgroups?|conditional)\\b",
    "cohorts?\\s+[0-9]|loading dose|maintenance dose|ad libitum",
    "interrup|removed|deleted|discontinu|re-?collect|unchanged dose",
    "approval|reaction|as tolerated|during multiple dosing|\\bor\\s+[0-9]",
    "as clinically indicated|but not|instead of",
    "(?:\\x{00b1}|\\+/-)\\s*[0-9.]+\\s*(?:%|percent)",
    "[0-9]\\s*(?:to|-|\u2013)\\s*[0-9.]+\\s*(?:min|h)",
    "[+-]\\s*[0-9.]+\\s*/\\s*[+-]?\\s*[0-9]",
    sep = "|"
  )
  if (grepl(ambiguous, text, ignore.case = TRUE, perl = TRUE)) {
    return("Conditional, ranged or amended schedule. Verify scope.")
  }
  if (any(nzchar(candidates$reason))) {
    return("Held with conflicting batch. Review all timing statements.")
  }
  if (length(unique(time_scale(candidates$unit))) > 1L) {
    return("Mixed time units in the selected schedule.")
  }
  durations <- candidates$time[candidates$event == "iv_infusion"]
  if (anyDuplicated(candidates[c("event", "time")]) ||
        length(unique(durations)) > 1L) {
    return("Competing time points or infusion schedules. Verify scope.")
  }
  ""
}

#' Keep the literal reference. Do not choose a time origin for the reviewer.
#' @noRd
timing_reference <- function(text) {
  pattern <- paste(
    "(?:start|end|completion|initiation) of (?:the )?(?:IV )?infusion",
    "Day\\s+[0-9]+|post[ -]?(?:dose|infusion)|after (?:the )?dose",
    sep = "|"
  )
  matches <- gregexpr(pattern, text, ignore.case = TRUE, perl = TRUE)
  vapply(regmatches(text, matches), paste,
    collapse = "; ", FUN.VALUE = character(1), USE.NAMES = FALSE
  )
}

#' @noRd
timing_row <- function(lines, i, event, time, unit, offset, offset_unit,
                       reason = "") {
  data.frame(
    event = event, line = lines$line[i], time = time, unit = unit,
    plus_minus = offset, offset_unit = offset_unit,
    reference = timing_reference(lines$text[i]),
    location = lines$location[i], quote = lines$text[i], reason = reason,
    row.names = NULL
  )
}

#' Bind the nominal value and deviation before comparing any model values.
#' The unit may follow both numbers, as in "60 (+/- 5) minutes".
#' @noRd
timing_evidence <- function(lines) {
  number <- "([0-9]+(?:\\.[0-9]+)?)"
  unit <- "(minutes?\\b|mins?\\b|hours?\\b|hrs?\\b|h\\b)"
  start <- "(?<![A-Za-z0-9.+\\x{00b1}-])"
  window <- paste0(
    start, "(?:", number, "\\s+and\\s+)?", number, "(?:-|\\s*)", unit, "?",
    "\\s*(?:\\(Day\\s+[0-9]+\\)\\s*)?\\(?\\s*(?:\\x{00b1}|\\+/-)\\s*",
    number, "(?![0-9]|\\.[0-9])\\s*\\)?\\s*", unit, "?"
  )
  nominal <- paste0(start, number, "[- ]*", unit)
  pk <- "\\bPK\\b|pharmacokinetic"
  non_pk <- paste(
    "vital sign|\\bECG\\b|blood pressure|\\bPD\\b|pharmacodynamic",
    "safety assessment|stability|sample storage|centrifug|laboratory tests?",
    sep = "|"
  )
  infusion <- paste(
    "\\b(?:intravenous|IV)\\b.{0,40}\\binfus",
    "\\binfus(?:ed|ion).{0,30}\\bIV\\b",
    sep = "|"
  )
  reference <- paste(
    "post[ -]?infusion",
    "(?:end|start|completion) of (?:the )?(?:IV )?infusion",
    sep = "|"
  )
  duration <- paste(
    "\\bover\\s+(?:a\\s+)?[0-9]|\\bduration\\b",
    "[0-9.]+\\s*minutes?\\)?\\s+IV infusion",
    sep = "|"
  )
  rows <- list()
  header <- -Inf
  for (i in seq_len(nrow(lines))) {
    text <- lines$text[i]
    has <- function(pattern, x = text) {
      grepl(pattern, x, ignore.case = TRUE, perl = TRUE)
    }
    if (has(pk)) header <- i
    if (has(non_pk)) {
      header <- -Inf
      next
    }
    previous <- if (i > 1L) lines$text[i - 1L] else ""
    clock <- has(reference)
    wrapped <- has(infusion, previous) && has("over\\s*$", previous)
    iv <- !clock && ((has(infusion) && has(duration)) || wrapped)
    if (has("pre[ -]?dose|prior to dosing")) next
    in_table <- i - header <= 8L && has("^[^A-Za-z0-9]*[0-9]")
    if (!iv && !has(pk) && !in_table) next
    if (!iv && has("\\binfus") && !clock) next
    event <- if (iv) "iv_infusion" else "pk_draw"
    matches <- gregexec(window, text, perl = TRUE, ignore.case = TRUE)
    hits <- regmatches(text, matches)[[1]]
    if (!length(hits)) {
      if (iv) {
        match <- regexec(nominal, text, perl = TRUE, ignore.case = TRUE)
        m <- regmatches(text, match)[[1]]
        if (length(m)) {
          rows[[length(rows) + 1L]] <- timing_row(
            lines, i, event, as.numeric(m[2]), m[3], NA_real_, "",
            "No explicit symmetric deviation. Verify tolerances."
          )
        }
      }
      next
    }
    for (j in seq_len(ncol(hits))) {
      m <- hits[, j]
      times <- as.numeric(m[2:3][nzchar(m[2:3])])
      printed <- if (nzchar(m[4])) m[4] else m[6]
      offset_unit <- m[6]
      delta <- as.numeric(m[5])
      mixed <- time_scale(printed) != time_scale(offset_unit)
      values <- c(times, delta)
      reason <- if (!nzchar(offset_unit) || mixed) {
        "Missing or mixed time units. No conversion applied."
      } else if (iv && has(pk)) {
        "Multiple events on one line. Verify timing scope."
      } else if (any(!is.finite(values) | values <= 0)) {
        "Expected a positive time and symmetric deviation."
      } else if (nchar(text) > 1000L || (iv && length(times) > 1L)) {
        "Ambiguous or oversized timing statement."
      } else {
        ""
      }
      for (time in times) {
        rows[[length(rows) + 1L]] <- timing_row(
          lines, i, event, time, printed, delta, offset_unit, reason
        )
      }
    }
  }
  if (length(rows)) {
    return(do.call(rbind, rows))
  }
  timing_row(
    lines, integer(), character(), numeric(), character(),
    numeric(), character(), character()
  )
}

#' @noRd
match_fact <- function(f, candidates, lines) {
  i <- which(
    candidates$line == f$line & candidates$event == f$event &
      candidates$time == f$time
  )
  if (length(i) != 1L) {
    return(timing_row(
      lines, match(f$line, lines$line), f$event, NA_real_, "", NA_real_,
      "", "Event or nominal time not uniquely supported by the cited line."
    ))
  }
  row <- candidates[i, ]
  mixed <- time_scale(f$unit) != time_scale(row$unit)
  if (!nzchar(row$reason) && (mixed || f$plus_minus != row$plus_minus)) {
    row$reason <- "Time unit or deviation disagrees with the citation."
  }
  row
}
