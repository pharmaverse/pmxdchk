# Render the narrative and aggregate figures offline from the repository root.
root <- "dev/benchmark_external"
labels <- c(
  tobramycin = "Tobramycin", veralipride = "Veralipride",
  theophylline = "Theophylline", remifentanil = "Remifentanil",
  ceftolozane = "Ceftolozane + tazobactam"
)
render_report <- function(filename, title, caption, legend, note, scores, table_number) {
  md <- readLines(paste0("docs/", filename, ".md"), encoding = "UTF-8", warn = FALSE)
  body <- commonmark::markdown_html(paste(md, collapse = "\n"), extensions = "table")
  body <- gsub('href="external_validation.md"', 'href="external_validation.html"', body, fixed = TRUE)
  stopifnot(setequal(names(labels), rownames(scores)), all(is.finite(scores)))
  bars <- vapply(names(labels), function(study) {
    pct <- 100 * scores[study, ]
    values <- sprintf(paste0(
      '<div class="bar %s"><span class="rail"><i style="width:%.2f%%"></i></span>',
      '<span class="value"><span class="sr">%s </span>%.1f%%</span></div>'
    ), c("dv_x10", "dv_x100"), pct, legend, pct)
    paste0(
      '<div class="pair"><b>', labels[[study]], "</b><div>",
      paste(values, collapse = ""), "</div></div>"
    )
  }, character(1))
  figure <- paste0(
    "<figure><figcaption>", caption, "</figcaption>",
    '<div class="key"><span>', paste(legend, collapse = "</span><span>"), "</span></div>",
    paste(bars, collapse = "\n"), "<small>", note, "</small></figure>"
  )
  tables <- gregexpr("<table>", body, fixed = TRUE)[[1]]
  stopifnot(length(tables) >= table_number)
  # Place the chart alongside the corresponding study table.
  split <- tables[table_number] - 1L
  body <- paste0(substr(body, 1, split), figure, substring(body, split + 1L))
  body <- gsub("<table>", '<div class="table-wrap" tabindex="0"><table>', body, fixed = TRUE)
  body <- gsub("</table>", "</table></div>", body, fixed = TRUE)
  headers <- regmatches(body, gregexpr("<h2>[^<]+</h2>", body))[[1]]
  titles <- gsub("</?h2>", "", headers)
  slugs <- gsub("[^a-z]+", "-", tolower(titles))
  for (i in seq_along(titles)) {
    body <- sub(headers[i], sprintf('<h2 id="%s">%s</h2>', slugs[i], titles[i]), body, fixed = TRUE)
  }
  nav <- paste(sprintf('<a href="#%s">%s</a>', slugs, titles), collapse = " ")
  style <- readLines(file.path(root, "report.css"), warn = FALSE)
  writeLines(c(
    '<!doctype html><html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width,initial-scale=1">',
    paste0("<title>", title, "</title>"), "<style>", style, "</style></head>",
    '<body><header><a href="#top">pmxdchk</a><span>External validation / Rule engine</span></header>',
    '<main id="top"><nav aria-label="Report sections">', nav, "</nav><article>", body,
    "</article></main></body></html>"
  ), paste0("docs/", filename, ".html"), useBytes = TRUE)
}

s <- read.csv(file.path(root, "results", "sample_stress.csv"))
s <- s[s$position == "all" & s$study != "nimotuzumab", ]
scores <- vapply(c("dv_x10", "dv_x100"), function(challenge) {
  d <- s[s$challenge == challenge, ]
  stats::setNames(d$hit / d$tested, d$study)[names(labels)]
}, numeric(length(labels)))
rownames(scores) <- names(labels)
render_report(
  "external_validation", "External validation of pmxdchk rules",
  "Detection by study", c("10-fold increase", "100-fold increase"),
  paste(
    "Share of single-record changes detected at the original row,",
    "including small groups in the denominator. Default cutoff: 5 MAD."
  ),
  scores, 4L
)

p <- read.csv(file.path(root, "comparison", "paired_samples.csv"))
p <- p[p$challenge == "dv_x10", ]
paired <- cbind(p$new_high, p$combined) / p$paired_review
rownames(paired) <- p$study
render_report(
  "external_validation_comparison", "PK rule revalidation: before and after",
  "Tenfold concentration changes by study", c("New default", "With secondary review"),
  paste(
    "One observation changed per trial. Both modes use the same rows,",
    "including groups below the minimum size. The optional tier is off by default."
  ),
  paired, 6L
)
