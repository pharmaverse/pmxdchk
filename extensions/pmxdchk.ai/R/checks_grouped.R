#' Compare within confirmed strata. Missing identifiers cannot form a group.
#' @noRd
check_grouped <- function(d, rows, rule, v, group) {
  k <- rule$kind
  need <- switch(k,
    min_samples = c("EVID", "MDV", "DV"),
    change = "TIME",
    baseline = c("TIME", v[1]),
    locf = c("TIME", v[1]),
    c("TIME", "EVID")
  )
  if (!all(need %in% names(d))) {
    return(rule_gap("Required inputs missing."))
  }
  if (k == "predose" && !nzchar(rule$where)) {
    return(rule_gap("Select predose observations explicitly.", "review"))
  }
  if (k == "washout" && rule$field %in% group) {
    return(rule_gap("Group across periods, not within period.", "review"))
  }
  if ("TIME" %in% need && !any(is.finite(d$TIME[rows]))) {
    return(rule_gap("No usable time values."))
  }
  keys <- d[group]
  invalid <- Reduce(`|`, lapply(keys, missing_value))
  if (any(invalid[rows])) {
    return(rule_gap("Missing group identifiers.", "review"))
  }
  ids <- vctrs::vec_group_id(keys)
  groups <- split(rows, ids[rows])
  needs_context <- c("predose", "baseline", "locf", "interval", "washout")
  context <- if (k %in% needs_context) {
    split(seq_len(nrow(d)), ids)
  }
  compare <- function(i, bad) {
    data.frame(row = as.integer(i), bad = as.logical(bad))
  }
  check <- function(i) {
    if (k == "min_samples") {
      usable <- d$EVID[i] %in% 0 & d$MDV[i] %in% 0 &
        is.finite(d$DV[i]) & !is_blq(d[i, , drop = FALSE])
      return(compare(i[1], sum(usable) < number(v)))
    }
    t <- d$TIME
    if (k %in% c("interval", "washout")) {
      doses <- i[d$EVID[i] %in% c(1, 4)]
      all_rows <- context[[as.character(ids[i[1]])]]
      return(compare_schedule(d, doses, rule, all_rows))
    }
    i <- i[order(t[i], i)]
    if (k == "change") {
      x <- number(d[[rule$field]][i])
      keep <- which(is.finite(x))
      if (length(keep) < 2L) {
        return(NULL)
      }
      current <- keep[-1]
      previous <- keep[-length(keep)]
      gap <- t[i[current]] - t[i[previous]]
      delta <- abs(x[current] - x[previous])
      bad <- delta > (number(v[1]) + rule$tolerance) * abs(x[previous])
      bad[!is.finite(gap) | x[previous] == 0] <- NA
      use <- !is.finite(gap) | gap <= number(v[2])
      return(compare(i[current[use]], bad[use]))
    }
    all_rows <- context[[as.character(ids[i[1]])]]
    if (k == "predose") {
      obs <- i[d$EVID[i] %in% 0]
      doses <- all_rows[d$EVID[all_rows] %in% c(1, 4)]
      lead <- vapply(obs, function(j) {
        if (!is.finite(t[j])) {
          return(NA_real_)
        }
        later <- doses[doses > j]
        if (!length(later)) {
          return(NA_real_)
        }
        between <- all_rows[all_rows > j & all_rows <= later[1]]
        if (any(d$EVID[between] %in% c(3, 4))) return(NA_real_)
        earlier <- doses[doses < j]
        if (length(earlier) && "ADDL" %in% names(d)) {
          last <- earlier[length(earlier)]
          # A repeat may intervene before the explicit dose.
          if (isTRUE(d$ADDL[last] > 0)) return(NA_real_)
        }
        lag <- t[later[1]] - t[j]
        if (!is.finite(lag) || lag < 0) {
          return(NA_real_)
        }
        lag
      }, numeric(1))
      bad <- lead < number(v[1]) - rule$tolerance |
        lead > number(v[2]) + rule$tolerance
      return(compare(obs, bad))
    }
    # An earlier source measurement can be outside the target record filter.
    measured <- number(d[[v[1]]])
    valid <- is.finite(t[all_rows]) & is.finite(measured[all_rows])
    available <- all_rows[valid]
    target <- number(d[[rule$field]])
    expected <- vapply(i, function(j) {
      if (k == "baseline") {
        window <- number(v[2:3])
      } else {
        if (!is.finite(t[j])) {
          return(NA_real_)
        }
        window <- c(t[j] - number(v[2]), t[j])
      }
      within <- available[t[available] >= window[1] & t[available] <= window[2]]
      if (!length(within)) {
        return(NA_real_)
      }
      last <- within[t[within] == max(t[within])]
      values <- unique(measured[last])
      if (length(values) != 1L) NA_real_ else values
    }, numeric(1))
    bad <- !is.finite(target[i]) | abs(target[i] - expected) > rule$tolerance
    bad[!is.finite(expected)] <- NA
    compare(i, bad)
  }
  checks <- do.call(rbind, lapply(groups, check))
  if (is.null(checks) || !nrow(checks)) {
    return(rule_gap("No eligible comparison."))
  }
  reason <- switch(k,
    min_samples = "Fewer quantifiable samples than required.",
    change = "Change exceeds the confirmed threshold.",
    washout = "Gap between periods is shorter than planned.",
    interval = "Dosing interval differs from plan.",
    predose = "Predose sample outside the confirmed window.",
    "Derived value differs from the verified source window."
  )
  assessed(
    checks$row, checks$bad, reason,
    if (k == "min_samples") "group" else "record"
  )
}

#' Account for scheduled repeats without generating unbounded synthetic rows.
#' @noRd
compare_schedule <- function(d, i, rule, all_rows) {
  if (!length(i)) {
    return(NULL)
  }
  t <- d$TIME[i]
  n <- length(i)
  addl <- if ("ADDL" %in% names(d)) d$ADDL[i] else rep(0, n)
  addl[is.na(addl)] <- 0
  ii <- if ("II" %in% names(d)) d$II[i] else rep(NA_real_, n)
  invalid <- !is.finite(t) | !is.finite(addl) | addl < 0 | addl %% 1 != 0 |
    (addl > 0 & (!is.finite(ii) | ii <= 0))
  last <- t + ifelse(addl > 0, addl * ii, 0)
  last[invalid] <- NA_real_
  limit <- number(rule$values)
  tol <- rule$tolerance
  gap <- c(NA_real_, t[-1] - last[-n])
  gap[!is.finite(gap) | gap < 0] <- NA_real_
  if (rule$kind == "washout") {
    periods <- as.character(d[[rule$field]][i])
    change <- c(FALSE, periods[-1] != periods[-n])
    if (any(missing_value(periods))) {
      return(data.frame(row = i, bad = rep(NA, n)))
    }
    return(data.frame(row = i[change], bad = gap[change] < limit - tol))
  }
  bad <- abs(gap - limit) > tol
  # A reset breaks a dosing sequence. Do not infer a missing dose across it.
  resets <- cumsum(d$EVID[all_rows] %in% c(3, 4))[match(i, all_rows)]
  compare <- c(FALSE, diff(resets) == 0)
  scheduled <- addl > 0 & !invalid
  wrong <- abs(ii - limit) > tol
  bad[!compare & scheduled] <- wrong[!compare & scheduled]
  bad[scheduled & wrong] <- TRUE
  bad[invalid] <- NA
  keep <- compare | scheduled | invalid
  data.frame(row = i[keep], bad = bad[keep])
}
