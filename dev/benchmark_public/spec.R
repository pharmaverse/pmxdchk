# Local comparator for these two dictionary layouts, not a generic ADaM reader.
# No observations, identifiers or XPT values are included in the model input.
audit_specs <- function(directory, download = FALSE) {
  manifests <- read_table("pilot_data.csv")
  for (i in seq_len(nrow(manifests))) {
    m <- manifests[i, ]
    file <- file.path(directory, m$file)
    if (!file.exists(file) && download) {
      stopifnot(startsWith(m$url, "https://"), basename(m$file) == m$file)
      utils::download.file(m$url, file, mode = "wb", quiet = TRUE)
    }
    if (!file.exists(file) ||
      digest::digest(file = file, algo = "sha256") != m$sha256) {
      stop("Missing or changed reference XPT: ", m$file)
    }
  }
  rules <- list()
  summaries <- list()
  for (id in c("E2E", "PILOT")) {
    file <- file.path(directory, sources$file[sources$id == id])
    stopifnot(digest::digest(file = file, algo = "sha256") ==
      sources$sha256[sources$id == id])
    vars <- readxl::read_excel(file, sheet = "Variables")
    sets <- readxl::read_excel(file, sheet = "Datasets")
    for (j in seq_len(nrow(sets))) {
      dataset <- sets$Dataset[j]
      v <- vars[vars$Dataset == dataset, ]
      fields <- v$Variable
      stopifnot(nrow(v) > 0, !anyDuplicated(fields))
      type <- tolower(v[["Data Type"]])
      stopifnot(all(type %in% c("text", "integer", "float", "num")))
      chars <- type == "text"
      v$Length <- as.numeric(v$Length)
      key <- trimws(split_parts(sets[["Key Variables"]][j], ","))
      absent <- setdiff(key, fields)
      stopifnot(!anyNA(v$Length[chars]), length(key) > 0)
      add <- function(kind, field, values, group = "") {
        data.frame(
          source = id, dataset, kind, field, values, group, unit = "",
          where = "", tolerance = 0
        )
      }
      rules[[dataset]] <- rbind(
        add("type", fields, ifelse(chars, "character", "numeric")),
        add("length", fields[chars], as.character(v$Length[chars])),
        add("key", "", "", paste(key, collapse = ";"))
      )
      summary <- data.frame(
        source = id, dataset, variables = nrow(v), text = sum(chars),
        contiguous_order = identical(as.integer(v$Order), seq_len(nrow(v))),
        missing_key_fields = paste(absent, collapse = ";"),
        rows = NA_integer_, missing_columns = NA_integer_, extra_columns = NA_integer_,
        bad_types = NA_integer_, date_columns = NA_integer_,
        over_length = NA_integer_, long_rows = NA_integer_, long_fields = "",
        missing_keys = NA_integer_, duplicate_keys = NA_integer_
      )
      if (id == "PILOT") {
        xpt <- paste0(tolower(dataset), ".xpt")
        stopifnot(xpt %in% manifests$file)
        x <- haven::read_xpt(file.path(directory, xpt))
        summary$rows <- nrow(x)
        summary$missing_columns <- length(setdiff(fields, names(x)))
        summary$extra_columns <- length(setdiff(names(x), fields))
        if (!summary$missing_columns) {
          # Compare storage families, not integer semantics or SAS byte widths.
          dates <- vapply(x[fields], inherits, logical(1), what = "Date")
          summary$date_columns <- sum(dates)
          storage <- vapply(x[fields], typeof, character(1))
          summary$bad_types <- sum(!ifelse(chars, storage == "character",
            storage %in% c("double", "integer")
          ))
          too_long <- lapply(which(chars), function(k) {
            which(nchar(x[[fields[k]]]) > v$Length[k])
          })
          long <- lengths(too_long) > 0
          summary$over_length <- sum(long)
          summary$long_rows <- length(unique(unlist(too_long)))
          summary$long_fields <- paste(fields[chars][long], collapse = ";")
          keys <- x[key]
          missing <- Reduce("|", lapply(keys, function(z) {
            is.na(z) | !nzchar(trimws(as.character(z)))
          }))
          summary$missing_keys <- sum(missing)
          summary$duplicate_keys <- sum(vctrs::vec_duplicate_detect(keys))
        }
      }
      summaries[[dataset]] <- summary
    }
  }
  selected <- cases[startsWith(cases$case, "S"), ]
  scored <- lapply(seq_len(nrow(selected)), function(i) {
    x <- selected[i, ]
    r <- rules[[x$scope]]
    candidate <- r[r$field == x$field, ]
    expected <- targets[targets$case == x$case, ]
    hits <- match_targets(expected, candidate)
    hold <- x$target == "key" && nzchar(summaries[[x$scope]]$missing_key_fields)
    data.frame(
      case = x$case, dataset = x$scope, expected = nrow(expected),
      proposed = nrow(candidate), matched = sum(!is.na(hits)),
      hold = hold
    )
  })
  list(sets = do.call(rbind, summaries), selected = do.call(rbind, scored))
}
