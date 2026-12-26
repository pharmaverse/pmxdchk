#' @noRd
spec_rules <- function(v, lines, keys) {
  batch <- new.env(parent = emptyenv())
  batch$proposals <- list()
  batch$issues <- list()
  hold <- function(i, reason) {
    batch$issues[[length(batch$issues) + 1L]] <- review_lines(lines, i, reason)
  }
  add <- function(i, kind, value = "", group = "") {
    rule <- normal_rule(list(
      kind = kind, field = if (kind == "key") "" else v$Variable[i],
      values = value, unit = "", where = "", group = group, tolerance = 0,
      line = i, quote = lines$text[i]
    ), lines, "Local spec")
    batch$proposals[[length(batch$proposals) + 1L]] <- rule
  }
  fields <- v$Variable
  duplicate <- vctrs::vec_duplicate_detect(toupper(fields))
  invalid <- !vapply(fields, valid_field, logical(1))
  long <- nchar(lines$text[seq_len(nrow(v))]) > 1000L
  usable <- !(duplicate | invalid | long)
  if (any(duplicate)) hold(which(duplicate), "Duplicate variable name.")
  if (any(invalid)) hold(which(invalid), "Missing or invalid variable name.")
  if (any(long)) hold(which(long), "Metadata row exceeds citation limit.")
  positions <- FALSE
  if (!is.null(v$Order)) {
    order <- number(v$Order)
    problems <- which(!usable | !grepl("^[0-9]+$", v$Order) |
                        !order %in% seq_len(nrow(v)) |
                        vctrs::vec_duplicate_detect(order))
    positions <- !length(problems)
    if (!positions) {
      hold(problems, "Verify column order: missing or ambiguous positions.")
    }
  }
  for (i in which(usable)) {
    type <- if (is.null(v$Type)) "" else tolower(v$Type[i])
    if (type %in% c("text", "char", "character", "string")) {
      add(i, "type", "character")
      if (!is.null(v$Length)) {
        width <- v$Length[i]
        if (grepl("^[1-9][0-9]*$", width) && is.finite(number(width))) {
          add(i, "length", width)
        } else {
          hold(i, "Missing or invalid character length.")
        }
      }
    } else if (type %in% c("integer", "float", "num", "numeric", "double")) {
      add(i, "type", "numeric")
    } else {
      hold(i, "Missing or unsupported storage type.")
    }
    if (positions) add(i, "position", v$Order[i])
  }

  key_lines <- setdiff(lines$line, seq_len(nrow(v)))
  if (length(key_lines)) {
    if (length(key_lines) != 1L || length(keys) != 1L || !nzchar(keys) ||
          nchar(lines$text[key_lines]) > 1000L) {
      hold(key_lines, "Missing or ambiguous dataset key declaration.")
    } else {
      key <- trimws(strsplit(keys, "[,;]")[[1]])
      missing <- setdiff(key, fields[usable])
      if (!valid_field(key) || anyDuplicated(key) || grepl("[,;]$", keys)) {
        hold(key_lines, "Invalid or repeated key fields.")
      } else if (length(missing)) {
        absent <- paste(missing, collapse = ", ")
        hold(key_lines, paste("Undeclared or ambiguous key:", absent))
      } else {
        add(key_lines, "key", group = paste(key, collapse = ";"))
      }
    }
  }
  list(
    proposals = if (length(batch$proposals)) {
      do.call(rbind, batch$proposals)
    } else {
      data.frame()
    },
    review = if (length(batch$issues)) {
      do.call(rbind, batch$issues)
    } else {
      review_lines(lines, integer(), character())
    }
  )
}
