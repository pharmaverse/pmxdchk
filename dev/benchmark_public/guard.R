# Post-hoc support screen, not clinical approval. Intentionally narrow:
# it can return "candidate" for two templates only; everything else is held.
source_screen <- function(rule) {
  text <- rule$quote
  if (nzchar(rule$where) || nzchar(rule$group) || rule$tolerance != 0 ||
    !rule$kind %in% c("dose", "eligibility")) {
    return("out_of_scope")
  }
  match <- function(pattern) grepl(pattern, text, ignore.case = TRUE, perl = TRUE)
  values <- suppressWarnings(as.numeric(split_parts(rule$values)))
  found <- regmatches(text, gregexpr("[0-9]+(?:\\.[0-9]+)?", text, perl = TRUE))[[1]]
  if (!length(values) || !all(values %in% as.numeric(found))) {
    return("number")
  }
  if (!nzchar(rule$unit) || !grepl(rule$unit, text, fixed = TRUE)) {
    return("unit")
  }
  if (rule$kind == "eligibility") {
    if (!match("inclusive") && !(match("\u2265") && match("\u2264"))) {
      return("bounds")
    }
    if (rule$field == "AGE" && match("\\bage[d]?\\b|\\byears?\\b")) {
      return("candidate")
    }
    if (rule$field == "BMI" && match("\\bbmi\\b|body[ -]mass index")) {
      return("candidate")
    }
    return("variable")
  }
  # A strength, a list of alternatives or an unqualified past dose is not
  # sufficient evidence for a universal dose rule.
  amounts <- regmatches(text, gregexpr(
    "[0-9]+(?:\\.[0-9]+)?[ -]*(?:mg|mcg|g)\\b", text,
    perl = TRUE
  ))[[1]]
  if (length(values) != 1L || length(amounts) != 1L ||
    !match("will receive|will be administered|receive a single") ||
    match("placebo|cohort|vial|mg[/]|mg per")) {
    return("context")
  }
  if (!identical(as.numeric(sub("[ -]*[a-z]+$", "", amounts)), values) ||
    sub("^[0-9. -]+", "", amounts) != rule$unit) {
    return("amount")
  }
  "candidate"
}

screen_panel <- function(root, mode, scores) {
  rows <- lapply(scores$cases$case, function(id) {
    f <- file.path(root, "runs", mode, paste0(id, ".rds"))
    p <- readRDS(f)$proposal
    if (!NROW(p)) {
      return(NULL)
    }
    decision <- vapply(seq_len(nrow(p)), function(i) {
      source_screen(p[i, ])
    }, character(1))
    data.frame(mode,
      case = id, index = seq_len(nrow(p)), decision,
      matched = seq_len(nrow(p)) %in% scores$matches[[id]]
    )
  })
  do.call(rbind, rows)
}
