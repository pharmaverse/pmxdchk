#' Reconcile only explicitly mapped columns, with stable local row references.
#' @noRd
check_source <- function(data, rows, source, rule) {
  if (is.null(source)) {
    return(rule_gap("Provide the approved source subset."))
  }
  keys <- key_pairs(rule$group)
  if (!all(c(names(keys), rule$field) %in% names(data)) ||
        !all(c(unname(keys), rule$values) %in% names(source))) {
    return(rule_gap("Analysis or source field unavailable."))
  }
  left <- data[rows, names(keys), drop = FALSE]
  right <- source[unname(keys)]
  names(right) <- names(left)
  left <- as.data.frame(lapply(left, as.character), check.names = FALSE)
  right <- as.data.frame(lapply(right, as.character), check.names = FALSE)
  ambiguous <- function(d) {
    vctrs::vec_duplicate_detect(d) | Reduce(`|`, lapply(d, missing_value))
  }
  match <- vctrs::vec_match(left, right)
  unknown <- ambiguous(left) | (!is.na(match) & ambiguous(right)[match])
  x <- data[[rule$field]][rows]
  y <- source[[rule$values]][match]
  mismatch <- as.character(x) != as.character(y)
  if (rule$tolerance > 0) {
    mismatch <- abs(number(x) - number(y)) > rule$tolerance
  }
  mismatch[missing_value(x) | missing_value(y)] <- NA
  mismatch[is.na(match)] <- TRUE
  mismatch[unknown] <- NA
  match[unknown] <- NA_integer_
  extra <- which(is.na(vctrs::vec_match(right, left)))
  bad <- c(mismatch, ifelse(ambiguous(right)[extra], NA, TRUE))
  assessed(
    c(rows, rep(NA_integer_, length(extra))), bad,
    "Unmatched key or source value mismatch.",
    source_rows = c(match, extra),
    uncertain = "Missing value, missing key or non-unique key."
  )
}
