# Static report figure, generated only from aggregate and per-case scores.
root <- Sys.getenv("PMXD_OUTPUT", file.path("dev", "benchmark_public", "results"))
read <- function(file) utils::read.csv(file.path(root, paste0(file, ".csv")))
panels <- read("panels")
pages <- read("page_targets")
search <- read("retrieval")
short <- subset(panels, panel == "holdout_study" & prompt == "focused")
values <- function(size) {
  x <- pages[pages$mode == paste0("pages", size), ]
  hits <- search$hits[search$mode == paste0("retrieve", size)]
  c(
    short$matched[short$model == paste0(size, "B")],
    sum(x$delivered), sum(x$individual),
    length(unique(unlist(strsplit(hits[nzchar(hits)], ";", fixed = TRUE))))
  )
}
data <- rbind(values("14"), values("4"))
stopifnot(identical(dim(data), c(2L, 4L)), all(data <= 12), all(short$expected == 12))
draw <- function(name) {
  ragg::agg_png(file.path(root, paste0(name, ".png")),
    width = 1800, height = 990,
    res = 180, background = "white"
  )
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  label <- function(x, y, text, size, color = "#192d3a", bold = FALSE,
                    just = "left") {
    grid::grid.text(text, x, y, just = just, gp = grid::gpar(
      col = color, fontsize = size, fontfamily = "Arial",
      fontface = if (bold) "bold" else "plain"
    ))
  }
  rect <- function(x, y, w, h, fill) {
    grid::grid.rect(x, y,
      width = w, height = h, just = c("left", "centre"),
      gp = grid::gpar(fill = fill, col = NA)
    )
  }
  ink <- c("#096b62", "#a54c23")
  if (name == "timing") {
    rows <- subset(read("timing_routes"), panel == "transfer" & method != "aliases")
    key <- paste(rows$model, rows$method)
    order <- c("R lexical", "4B strict", "14B strict", "4B screened", "14B screened")
    rows <- rows[match(order, key), ]
    stopifnot(nrow(rows) == 5, all(rows$expected == 15), all(rows$review_cases == 15))
    label(.04, .925, "PK timing: targets found and controls overcalled", 18, bold = TRUE)
    label(
      .04, .849, "23 selected excerpts from 14 new protocols  /  15 targets and 15 review-only excerpts",
      10, "#46606c"
    )
    label(.04, .735, "Method", 11, bold = TRUE)
    label(.34, .735, "Targets found", 11, ink[1], TRUE)
    label(.665, .735, "Controls with a proposal", 11, ink[2], TRUE)
    label(.34, .683, "Higher is better", 8.5, "#506573")
    label(.665, .683, "Lower is better", 8.5, "#506573")
    names <- c("R parser", "4B facts", "14B facts", "4B facts + R screen", "14B facts + R screen")
    for (i in seq_len(nrow(rows))) {
      y <- .594 - (i - 1) * .098
      label(.04, y, names[i], 10.5, bold = TRUE)
      value <- c(rows$matched[i], rows$overreach[i])
      for (j in 1:2) {
        x <- c(.34, .665)[j]
        rect(x, y, .205, .041, "#edf1f3")
        if (value[j]) rect(x, y, .205 * value[j] / 15, .041, ink[j])
        label(x + .29, y, paste0(value[j], " / 15"), 10, ink[j], TRUE, "right")
      }
    }
    rect(.04, .125, .92, .002, "#ccd7db")
    label(
      .04, .067, "Seven targets share one table. The R screen reuses the same replies. No clinical approvals.",
      9.3, "#405b67"
    )
    return(invisible(NULL))
  }
  label(.04, .929, "How much did the model recover?", 19, bold = TRUE)
  label(
    .04, .855, "12 prespecified dose, age and BMI targets  /  focused prompt",
    10.5, "#46606c"
  )
  for (j in 1:2) {
    x <- c(.665, .835)[j]
    rect(x, .92, .018, .032, ink[j])
    label(x + .027, .92, c("Qwen3 14B", "Qwen3 4B")[j], 9.5, ink[j], TRUE)
  }
  names <- c(
    "Selected lines", "Full page", "Full page, replay",
    "Automatic retrieval"
  )
  detail <- c(
    "12 short excerpts", "11 pages, batch validation",
    "Same replies, rule by rule", "75 candidates across 10 studies"
  )
  for (i in 1:4) {
    y <- .715 - (i - 1) * .165
    label(.04, y + .02, names[i], 11, bold = TRUE)
    label(.04, y - .038, detail[i], 8.8, "#506573")
    for (j in 1:2) {
      h <- y + c(.031, -.031)[j]
      rect(.34, h, .53, .043, "#edf1f3")
      if (data[j, i]) rect(.34, h, .53 * data[j, i] / 12, .043, ink[j])
      label(.958, h, paste0(data[j, i], " / 12"), 10, ink[j], TRUE, "right")
    }
  }
  rect(.04, .117, .92, .002, "#ccd7db")
  label(
    .04, .065, "Target matches only. Extra proposals and failed responses are audited separately.",
    9.3, "#405b67"
  )
}
draw("context")
draw("timing")
