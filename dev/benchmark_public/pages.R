# Recall on the same targets embedded in whole pages. The pages may contain
# other legitimate assertions, so do not report precision for this panel.
score_pages <- function(root, corpus, mode) {
  parse <- getFromNamespace("parse_extraction", "pmxdchk.ai")
  pages <- lapply(names(corpus$pages), function(key) {
    file <- file.path(root, "runs", mode, paste0(key, ".rds"))
    response <- readRDS(file)
    stopifnot(identical(response$excerpt_sha, corpus$page_hashes[[key]]))
    doc <- corpus$pages[[key]]
    raw <- tryCatch(
      jsonlite::parse_json(response$detail$text)$rules,
      error = function(e) NULL
    )
    # Counterfactual: same model reply, same line and parameter checks,
    # but a malformed sibling no longer discards the entire batch.
    individual <- NULL
    if (identical(response$detail$finish, "stop") && length(raw) <= 50L) {
      individual <- do.call(rbind, lapply(raw, function(r) {
        tryCatch(
          parse(list(rules = list(r), unresolved = list()), doc, "replay"),
          error = function(e) NULL
        )
      }))
    }
    ids <- names(corpus$page_map)[corpus$page_map == key]
    do.call(rbind, lapply(ids, function(id) {
      t <- targets[targets$case == id, ]
      stopifnot(nrow(t) == 1L)
      rows <- corpus$excerpts[[id]]$line
      hit <- function(p) {
        if (NROW(p) == 0) {
          return(FALSE)
        }
        any(!is.na(match_targets(t, p[p$line %in% rows, , drop = FALSE])))
      }
      # A raw parameter hit is diagnostic only. Do not repair the quote or
      # return any unvalidated rule to the caller.
      raw_hit <- any(vapply(raw, function(r) {
        isTRUE(tryCatch(
          {
            x <- as.data.frame(r, stringsAsFactors = FALSE)
            x$line %in% rows && same_rule(t, x)
          },
          error = function(e) FALSE
        ))
      }, logical(1)))
      data.frame(
        mode,
        case = id, page = key, lines = nrow(doc),
        batch_valid = !is.null(response$proposal),
        raw_parameters = raw_hit, individual = hit(individual),
        delivered = hit(response$proposal)
      )
    }))
  })
  do.call(rbind, pages)
}
