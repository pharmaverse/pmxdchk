## Builds the benchmark pages of the website: one page per benchmark case with
## a review form, the list of cases, the review page with the status of every
## case, and the review queue.
##
## Usage, from the package root:
##   Rscript dev/make_benchmark.R [output_dir] [reviews_url]
## Preview:  httpuv::runStaticServer("_benchmark")
##
## The cases are those of the test suite (tests/testthat/helper-benchmark.R
## and helper-benchmark-cases.R), one or more for every check of the
## checklist, and each page shows what the installed package makes of its
## case.
##
## A review is a GitHub discussion titled "Review: <case>", written by the
## form of the page. The pages are built without the reviews: the workflow
## benchmark-reviews.yml saves them to a file on the branch benchmark-reviews
## whenever one is published, and the pages read that file in the browser
## (dev/benchmark/status.js). So a review shows without the website being
## built again.

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args) > 0) args[1] else "_benchmark"
reviews_url <- if (length(args) > 1) {
  args[2]
} else {
  paste0(
    "https://raw.githubusercontent.com/pharmaverse/pmxdchk/",
    "benchmark-reviews/reviews.json"
  )
}

library(pmxdchk)
library(htmltools)
source(file.path("tests", "testthat", "helper-benchmark.R"))
source(file.path("tests", "testthat", "helper-benchmark-cases.R"))

repository <- "https://github.com/pharmaverse/pmxdchk"
site <- "https://pharmaverse.github.io/pmxdchk/"
required_reviews <- 2
catalogue <- check_catalogue()
domains <- c(
  structure = "Dataset structure", time = "Time", dosing = "Dosing",
  observations = "Observations", covariates = "Covariates",
  compartment = "Compartment and analyte", occasion = "Occasion",
  integrated = "Pooled studies", readiness = "Modeling readiness"
)

# ---- Cases -----------------------------------------------------------------

run_case <- function(case, under_review = TRUE) {
  findings <- run_benchmark_case(case)
  case$results <- attr(findings, "results")
  case$prepared <- attr(findings, "dataset")$data
  case$score <- score_benchmark(case, findings)
  case$under_review <- under_review
  case
}
cases <- c(
  lapply(benchmark_cases(), run_case),
  lapply(benchmark_real_cases(), run_case, under_review = FALSE)
)
under_review <- Filter(function(case) case$under_review, cases)

# ---- Page parts ------------------------------------------------------------

chip <- function(text) {
  tags$span(class = paste("chip", gsub(" ", "-", tolower(text))), text)
}
# The review status of a case, which the browser fills in.
status_chip <- function(case) {
  tags$span(class = "chip", `data-status` = case$id, "…")
}
kind <- function(case) {
  if (!case$under_review) {
    "Real data"
  } else if (length(case$flag) > 0) {
    "Must be flagged"
  } else {
    "Must stay quiet"
  }
}
kind_chip <- function(case) {
  tags$span(
    class = paste("chip", switch(kind(case),
      "Real data" = "real", "Must be flagged" = "flag", "quiet"
    )),
    kind(case)
  )
}
verdict <- function(case) {
  if (case$score$as_expected) {
    "As expected"
  } else if (length(case$score$problems$errors)) {
    "Error"
  } else if (!is.null(case$gap)) {
    "Known gap"
  } else {
    "Differs"
  }
}
verdict_chip <- function(case) {
  chip(verdict(case))
}
check_label <- function(id) {
  tagList(tags$code(id), " ", catalogue$title[match(id, catalogue$check_id)])
}

# htmltools lifts the content of a head tag out of what it renders, so a page
# is kept as its two parts until it is written.
page <- function(title, ..., depth = 0, scripts = NULL) {
  up <- strrep("../", depth)
  head <- tagList(
    tags$meta(charset = "utf-8"),
    tags$meta(
      name = "viewport", content = "width=device-width, initial-scale=1"
    ),
    tags$title(paste(title, "- pmxdchk benchmark")),
    tags$link(rel = "stylesheet", href = paste0(up, "style.css"))
  )
  body <- tags$body(
    `data-root` = up,
    tags$header(
      class = "top",
      tags$span(
        class = "home", tags$a(href = site, "pmxdchk"), " / Benchmark"
      ),
      tags$nav(
        tags$a(href = paste0(up, "index.html"), "All cases"),
        tags$a(href = paste0(up, "review/"), "Review"),
        tags$a(
          href = paste0(
            repository, "/blob/main/tests/testthat/helper-benchmark.R"
          ),
          "Source"
        )
      )
    ),
    ...,
    lapply(c("status.js", scripts), function(src) {
      tags$script(src = paste0(up, src))
    })
  )
  list(head = head, body = body)
}
write_page <- function(page, ...) {
  file <- file.path(out, ...)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(
    c(
      "<!doctype html>", "<html lang=\"en\">", "<head>",
      as.character(page$head), "</head>", as.character(page$body), "</html>"
    ),
    file,
    useBytes = TRUE
  )
}

case_plot <- function(case) {
  if (!any(is.finite(case$prepared$TIME))) {
    return(tags$p(class = "small", "No usable TIME values for a profile."))
  }
  flagged_rows <- unlist(lapply(case$results[case$score$flagged], function(r) {
    r$flagged_records[[".rowid"]]
  }))
  plot <- if (is.null(case$subject)) {
    pmxdchk:::plot_population_profile(
      case$prepared,
      flagged = case$prepared$.rowid %in% flagged_rows
    )
  } else {
    pmxdchk:::plot_finding_profiles(
      case$prepared, as.character(case$subject), flagged_rows
    )
  }
  suppressMessages(pmxdchk:::report_plot(
    plot,
    width = 720, height = 320,
    alt = paste("Concentration-time profile of the case", case$id)
  ))
}

case_records <- function(case) {
  data <- case$data
  rows <- if (is.null(case$subject)) {
    seq_len(min(12, nrow(data)))
  } else {
    utils::head(which(data$ID %in% case$subject), 24)
  }
  shown <- cbind(row = rows, data[rows, , drop = FALSE])
  tags$table(
    tags$thead(tags$tr(lapply(names(shown), tags$th))),
    tags$tbody(lapply(seq_along(rows), function(i) {
      tags$tr(
        class = if (rows[i] %in% case$changed) "changed",
        lapply(shown[i, ], function(value) tags$td(format(value)))
      )
    }))
  )
}

csv_link <- function(case) {
  text <- paste(
    utils::capture.output(utils::write.csv(case$data, row.names = FALSE)),
    collapse = "\n"
  )
  tags$a(
    href = paste0(
      "data:text/csv;charset=utf-8,", utils::URLencode(text, reserved = TRUE)
    ),
    download = paste0(case$id, ".csv"), "Download the dataset (CSV)"
  )
}

case_outcome <- function(case) {
  score <- case$score
  ids <- union(names(score$expected), union(score$flagged, score$problems$errors))
  show_set <- function(label, values) {
    text <- if (length(values)) paste(values, collapse = ", ") else "none"
    if (length(values) <= 8L) {
      return(tags$div(paste0(label, ": ", text)))
    }
    tags$details(tags$summary(paste0(label, " (", length(values), ")")), text)
  }
  tags$table(
    tags$thead(tags$tr(
      tags$th("Check"), tags$th("Expected"), tags$th("Result"),
      tags$th("What the package says")
    )),
    tags$tbody(lapply(ids, function(id) {
      result <- case$results[[id]]
      expected <- score$expected[id]
      if (is.na(expected)) expected <- "no flag"
      assert_rows <- id %in% names(case$rows)
      assert_subjects <- id %in% names(case$subjects)
      assert_targets <- id %in% names(case$targets)
      tags$tr(
        tags$td(check_label(id)),
        tags$td(
          expected,
          if (assert_rows) show_set("Rows", case$rows[[id]]),
          if (assert_subjects) show_set("IDs", case$subjects[[id]]),
          if (assert_targets) show_set("Targets", case$targets[[id]]),
          if (id %in% names(case$priority)) show_set("Priority", case$priority[[id]]),
          lapply(names(case$evidence[[id]]), function(key) {
            show_set(key, case$evidence[[id]][[key]])
          })
        ),
        tags$td(
          chip(if (is.null(result)) "missing" else result$status),
          if (assert_rows) {
            show_set("Rows", result$flagged_records[[".rowid"]])
          },
          if (assert_subjects) show_set("IDs", result$subjects),
          if (assert_targets) show_set("Targets", benchmark_targets(result)),
          if (id %in% names(case$priority)) show_set("Priority", result$severity),
          lapply(names(case$evidence[[id]]), function(key) {
            show_set(key, result$flagged_records[[key]])
          }),
          if (id %in% score$problems$wrong_priority) chip("Wrong priority"),
          if (id %in% score$problems$wrong_evidence) chip("Wrong evidence"),
          if (id %in% score$problems$wrong_rows) chip("Wrong rows"),
          if (id %in% score$problems$wrong_subjects) chip("Wrong IDs"),
          if (id %in% score$problems$wrong_targets) chip("Wrong targets")
        ),
        tags$td(result$message)
      )
    }))
  )
}

# The names of the inputs must not be those of a property of the form: an
# input named "dataset" would hide the data attributes from the script.
checklist_item <- function(id, priority) {
  item <- catalogue[match(id, catalogue$check_id), ]
  tagList(
    tags$p(
      tags$code(id), " ", tags$strong(item$title), " ",
      tags$span(class = "small", paste0(
        "Severity: ", priority,
        if (priority != item$severity) {
          paste0(" (catalogue default: ", item$severity, ")")
        }
      ))
    ),
    tags$p(tags$strong("Rule. "), item$rule),
    tags$p(tags$strong("Guidance. "), item$guidance)
  )
}

question <- function(name, label, anchor, prompt) {
  choice <- function(value) {
    tags$label(
      tags$input(type = "radio", name = name, value = value), " ", value
    )
  }
  tags$fieldset(
    class = "review-question", `data-label` = label,
    tags$legend(
      tags$a(href = anchor, tags$strong(paste0(label, ":"))), " ",
      tags$span(class = "review-prompt", prompt)
    ),
    tags$div(class = "review-choices", choice("Agree"), choice("Disagree"))
  )
}

review_form <- function(case) {
  tags$form(
    class = "review-form", hidden = NA, novalidate = NA,
    `data-benchmark` = case$id, `data-version` = case$version,
    `data-review-url` = paste0(repository, "/discussions/new?category=general"),
    `data-next-url` = paste0("review/next/?after=", case$id),
    question(
      "q_situation", "Situation", "#summary",
      "Would you agree that this situation occurs in real population PK data?"
    ),
    question(
      "q_dataset", "Dataset", "#dataset",
      paste(
        "Would you agree that the dataset shows the situation as it would",
        "look in practice?"
      )
    ),
    question(
      "q_expected", "Expected result", "#expected",
      if (length(case$skip)) {
        "Do you agree with the required skips and the other expected results?"
      } else if (length(case$flag) > 0) {
        "Would you agree that these checks should flag it, and no others?"
      } else {
        "Would you agree that no check should flag this dataset?"
      }
    ),
    tags$p(
      tags$label(
        `for` = "review-comments", tags$strong("Comments"),
        tags$span(class = "small", " Required if you disagree")
      ),
      tags$textarea(
        id = "review-comments", name = "comments",
        placeholder = "What should change before this case is final"
      )
    ),
    tags$p(
      class = "small",
      "Drafts save in this browser for this case version. Only a published",
      "GitHub discussion counts as a review. Skip a case you cannot judge."
    ),
    tags$p(class = "review-feedback", hidden = NA),
    tags$div(
      class = "review-prepared", hidden = NA,
      tags$textarea(readonly = NA, `aria-label` = "Review text for GitHub"),
      tags$a(class = "button", href = paste0("review/next/?after=", case$id),
             "Next case")
    ),
    tags$div(
      class = "review-actions",
      tags$button(type = "button", class = "review-skip", "Skip"),
      tags$button(type = "submit", class = "primary", "Open GitHub draft")
    )
  )
}

case_page <- function(case) {
  page(
    case$title,
    tags$section(
      class = "hero",
      tags$div(
        tags$div(
          class = "tag", kind(case),
          if (case$version > 1) paste0(" \u00b7 version ", case$version)
        ),
        tags$h1(case$title)
      ),
      tags$div(
        class = "stats",
        tags$div(
          class = "stat", tags$b(length(unique(stats::na.omit(case$data$ID)))),
          tags$span("distinct IDs")
        ),
        tags$div(
          class = "stat", tags$b(format(nrow(case$data), big.mark = ",")),
          tags$span(if (nrow(case$prepared) < nrow(case$data)) {
            paste0("input records; ", nrow(case$prepared), " retained")
          } else {
            "records"
          })
        ),
        tags$div(
          class = "stat", tags$b(length(case$flag)),
          tags$span("checks must flag")
        )
      )
    ),
    tags$main(
      if (case$under_review) {
        tags$section(
          class = "panel ask",
          tags$p(
            tags$strong("Review ask. "),
            "If you work with population PK data, answer three short",
            "questions in ", tags$a(href = "#your-review", "Your review"),
            ": the situation, the dataset, and the expected result.",
            "Agreeing with all three approves this case; disagreeing with",
            "any needs a comment."
          ),
          tags$p(
            class = "small",
            "We suggest spending no more than 5 minutes on a review."
          )
        )
      },
      tags$section(
        class = "panel", id = "summary",
        tags$h2("Summary", if (case$under_review) status_chip(case)),
        tags$p(case$about),
        if (length(case$settings)) {
          settings <- unlist(case$settings)
          tags$p("Run settings: ", tags$code(paste(
            names(settings), settings, sep = " = ", collapse = ", "
          )))
        },
        if (case$under_review) {
          tags$div(id = "case-reviews", `data-case` = case$id)
        }
      ),
      tags$section(
        class = "panel", id = "checklist",
        tags$h2("Checklist item"),
        checklist_item(case$check, case$results[[case$check]]$severity)
      ),
      tags$section(
        class = "panel", id = "dataset",
        tags$h2("Dataset"),
        case_plot(case),
        tags$details(
          open = if (!is.null(case$subject)) NA,
          tags$summary(
            if (is.null(case$subject)) {
              "The first records of the dataset"
            } else {
              paste0(
                "The records of subject ", case$subject,
                if (length(case$changed) > 0) ", changed records highlighted"
              )
            }
          ),
          tags$div(class = "table-scroll", case_records(case))
        ),
        tags$p(
          class = "small", csv_link(case), " to load it in the ",
          tags$a(href = paste0(site, "demo/"), "live demo"), "."
        )
      ),
      tags$section(
        class = "panel", id = "expected",
        tags$h2("Expected result", verdict_chip(case)),
        tags$p(
          class = "small",
          if (!case$under_review) {
            paste(
              "Every check that flags this dataset is listed, and the check",
              "that flagged most of it before the rules were revised."
            )
          } else if (length(case$skip)) {
            paste(
              "A skip means that the comparison cannot be made. It does",
              "not count as a pass. Only the listed flags are expected."
            )
          } else if (length(case$flag) > 0) {
            "Every check that flags this dataset is listed. No other may flag."
          } else {
            paste(
              "No check may flag this dataset. The checks listed are the",
              "ones most likely to take it for an error."
            )
          }
        ),
        tags$div(class = "table-scroll", case_outcome(case)),
        if (!is.null(case$gap)) {
          tags$p(
            tags$strong("Known gap. "),
            "The package does not give this result yet. ", case$gap
          )
        }
      ),
      if (case$under_review) {
        tags$section(
          class = "panel", id = "your-review",
          tags$h2("Your review"),
          review_form(case),
          tags$noscript("The review form needs JavaScript.")
        )
      }
    ),
    scripts = if (case$under_review) "review.js"
  )
}

case_table <- function(cases, up = "") {
  tags$table(
    tags$thead(tags$tr(
      tags$th("Case"), tags$th("Expectation"), tags$th("Result"),
      tags$th("Review")
    )),
    tags$tbody(lapply(cases, function(case) {
      tags$tr(
        tags$td(tags$a(href = paste0(up, case$id, ".html"), case$title)),
        tags$td(kind_chip(case)),
        tags$td(verdict_chip(case)),
        tags$td(if (case$under_review) status_chip(case))
      )
    }))
  )
}

# The cases of one domain of the checklist, check by check.
domain_table <- function(domain) {
  checks <- catalogue$check_id[
    catalogue$kind == "check" & catalogue$domain == domain
  ]
  rows <- lapply(sort(checks), function(id) {
    mine <- Filter(function(case) case$check == id, under_review)
    lapply(seq_along(mine), function(i) {
      case <- mine[[i]]
      tags$tr(
        if (i == 1) tags$td(rowspan = length(mine), check_label(id)),
        tags$td(tags$a(href = paste0(case$id, ".html"), case$title)),
        tags$td(kind_chip(case)),
        tags$td(verdict_chip(case)),
        tags$td(status_chip(case))
      )
    })
  })
  tags$table(
    tags$thead(tags$tr(
      tags$th("Check"), tags$th("Case"), tags$th("Expectation"),
      tags$th("Result"), tags$th("Review")
    )),
    tags$tbody(rows)
  )
}

coverage_table <- function() {
  checks <- catalogue[catalogue$kind == "check", ]
  count <- function(ids) {
    as.integer(table(factor(unlist(ids), levels = checks$check_id)))
  }
  must_flag <- count(lapply(under_review, function(case) case$flag))
  must_pass <- count(lapply(under_review, function(case) {
    setdiff(case$watch, c(case$flag, case$skip))
  }))
  must_skip <- count(lapply(under_review, function(case) case$skip))
  exact_rows <- count(lapply(under_review, function(case) names(case$rows)))
  exact_ids <- count(lapply(under_review, function(case) names(case$subjects)))
  targets <- count(lapply(under_review, function(case) names(case$targets)))
  tags$table(
    tags$thead(tags$tr(
      tags$th("Check"), tags$th("Must flag"), tags$th("Must pass"),
      tags$th("Must skip"), tags$th("Exact rows"), tags$th("Exact IDs"),
      tags$th("Summary targets")
    )),
    tags$tbody(lapply(seq_len(nrow(checks)), function(i) {
      tags$tr(
        tags$td(check_label(checks$check_id[i])),
        tags$td(must_flag[i]), tags$td(must_pass[i]),
        tags$td(must_skip[i]), tags$td(exact_rows[i]),
        tags$td(exact_ids[i]), tags$td(targets[i])
      )
    }))
  )
}

# ---- Pages -----------------------------------------------------------------

unlink(out, recursive = TRUE)
dir.create(out, recursive = TRUE)
file.copy(
  file.path(
    "dev", "benchmark", c("style.css", "status.js", "review.js", "queue.js")
  ),
  out
)

for (case in cases) {
  write_page(case_page(case), paste0(case$id, ".html"))
}

matched <- vapply(under_review, function(c) c$score$as_expected, logical(1))
positive <- vapply(under_review, function(c) length(c$flag) > 0, logical(1))
localized <- vapply(under_review, function(c) length(c$rows) > 0, logical(1))
score_text <- function(subset) {
  paste0(sum(matched[subset]), "/", sum(subset))
}
n_expected <- sum(matched)
n_gaps <- sum(vapply(under_review, function(case) {
  !case$score$as_expected && !is.null(case$gap)
}, logical(1)))
n_checks <- sum(catalogue$kind == "check")
n_covered <- length(unique(unlist(lapply(under_review, function(case) {
  union(case$flag, case$watch)
}))))
write_page(page(
  "Benchmark",
  tags$section(
    class = "hero",
    tags$div(tags$div(class = "tag", "pmxdchk"), tags$h1("Benchmark")),
    tags$div(
      class = "stats",
      tags$div(
        class = "stat", tags$b(length(under_review)), tags$span("cases")
      ),
      tags$div(
        class = "stat", tags$b(paste0(n_expected, "/", length(under_review))),
        tags$span("as expected")
      ),
      tags$div(
        class = "stat", tags$b(n_gaps), tags$span("known gaps")
      ),
      tags$div(
        class = "stat", tags$b(paste0(n_covered, "/", n_checks)),
        tags$span("checks with a case")
      )
    )
  ),
  tags$main(
    tags$section(
      class = "panel",
      tags$p(
        "A check is only useful if it flags what is wrong and stays quiet",
        "about what is not. These are the cases the checks of pmxdchk",
        as.character(utils::packageVersion("pmxdchk")), "are held to: small",
        "constructed datasets, each about one situation, with the result",
        "that is expected. Every check of the checklist has at least one",
        "error that it must flag, and where a study design looks like that",
        "error, a case that must not be flagged. The pages are built by",
        "running the checks on every case, so the results are those of the",
        "current package. A case marked as a known gap states a result the",
        "package does not give yet."
      ),
      tags$p(
        tags$strong("Matched cases. "),
        paste0(
          "Must flag: ", score_text(positive),
          ". Must stay quiet: ", score_text(!positive),
          ". Cases with exact row expectations: ", score_text(localized), "."
        )
      ),
      tags$p(
        "Each case must match the complete set of flags and any specified",
        "row numbers, subject IDs or targets (study and period keys,",
        "variables, pairs or DVIDs), priority and numerical evidence.",
        "Watched checks must run unless a skip is",
        "explicitly expected. Any execution error fails the case. These",
        "are regression results, not estimates of clinical sensitivity or",
        "specificity."
      ),
      tags$p(
        "The cases are constructed, so each needs the judgment of someone",
        "who works with population PK data. ",
        tags$a(class = "button primary", href = "review/", "Review the cases")
      )
    ),
    lapply(names(domains), function(domain) {
      tags$section(
        class = "panel", id = domain,
        tags$h2(domains[[domain]]),
        tags$div(class = "table-scroll", domain_table(domain))
      )
    }),
    tags$section(
      class = "panel",
      tags$h2("Real datasets"),
      tags$p(
        "Constructed cases show that a check reacts to a situation; they do",
        "not show that a real dataset is left alone. These two datasets of",
        "routine clinical care ship with R. Each flag that remains on them",
        "is something a reviewer would look at."
      ),
      tags$div(
        class = "table-scroll",
        case_table(Filter(function(case) !case$under_review, cases))
      )
    ),
    tags$section(
      class = "panel",
      tags$h2("Coverage"),
      tags$p(
        class = "small",
        "Counts of explicit expectations per check. A zero under Must pass",
        "means no negative control explicitly requires a completed pass.",
        "The last three columns count flags checked against specific",
        "records, subjects or summary targets."
      ),
      tags$div(class = "table-scroll", coverage_table())
    )
  )
), "index.html")

# What the browser needs to work out the status of the cases.
jsonlite::write_json(
  list(
    repository = repository, reviews = reviews_url,
    required = required_reviews,
    cases = lapply(under_review, function(case) {
      list(id = case$id, version = case$version)
    })
  ),
  file.path(out, "cases.json"),
  auto_unbox = TRUE
)

write_page(page(
  "Benchmark review",
  depth = 1,
  tags$section(
    class = "hero",
    tags$div(tags$div(class = "tag", "Benchmark"), tags$h1("Review")),
    tags$div(
      class = "stats",
      lapply(
        c("Approved", "Needs rework", "In review", "Not reviewed"),
        function(status) {
          tags$div(
            class = "stat", tags$b(`data-count` = status, "…"),
            tags$span(status)
          )
        }
      )
    )
  ),
  tags$main(
    tags$section(
      class = "panel",
      tags$p(
        tags$a(class = "button primary", href = "next/", "Start reviewing")
      ),
      tags$p(
        class = "small",
        "If you already started, this button takes you to your next case."
      )
    ),
    tags$section(
      class = "panel",
      tags$h2("Purpose"),
      tags$p(
        "The benchmark cases say what the checks of pmxdchk must flag and",
        "what they must leave alone. They are constructed, so this review",
        "asks pharmacometricians and the programmers who build population",
        "PK datasets to confirm that each case represents real work before",
        "it is final."
      ),
      tags$h2("How to review"),
      tags$ol(
        tags$li("Sign in to GitHub in your browser."),
        tags$li(
          "Select Start reviewing. The first time, enter your GitHub",
          "username, so the queue does not offer you a case you have",
          "already reviewed."
        ),
        tags$li("Read the Summary, the Dataset, and the Expected result."),
        tags$li(
          "Answer each question with Agree or Disagree. If you disagree,",
          "say why in the comments."
        ),
        tags$li(
          "Select Open GitHub draft, then Start discussion on GitHub.",
          "Return here and select Next case. Opening the draft alone does",
          "not publish your review."
        ),
        tags$li("Select Skip for a case you cannot judge.")
      ),
      tags$p(
        "Reviews are public discussions named ",
        tags$code("Review: <case>"), " in the ",
        tags$a(href = paste0(repository, "/discussions"), "Discussions"),
        " of the repository. A case passes when ", required_reviews,
        " reviewers approve it and nobody disagrees. A review shows in the",
        "status below a few minutes after it is published."
      ),
      tags$h2("After a review"),
      tags$p(
        "The discussion of a review stays open, and the case is talked",
        "about there. A case that a reviewer does not approve is reworked",
        "and gets a new version. Its earlier reviews are kept and no longer",
        "count, and Start reviewing offers the new version to its earlier",
        "reviewers first. Cases waiting for a second opinion come next.",
        "To change your mind about a case that was not",
        "reworked, open it from the status table and submit the form again:",
        "your latest review is the one that counts."
      )
    ),
    tags$section(
      class = "panel",
      tags$h2("Reviewers"),
      tags$div(id = "reviewers")
    ),
    tags$section(
      class = "panel",
      tags$h2("Status"),
      tags$div(class = "table-scroll", case_table(under_review, up = "../"))
    )
  )
), "review", "index.html")

write_page(page(
  "Next case",
  depth = 2,
  tags$main(
    tags$section(
      class = "panel queue",
      tags$form(
        class = "queue-ask", hidden = NA,
        tags$p(
          "Your GitHub username, so that the queue does not offer you a",
          "case you have already reviewed. Leave it empty to go on without."
        ),
        tags$input(name = "user", placeholder = "GitHub username"),
        tags$button(type = "submit", class = "primary", "Start")
      ),
      tags$div(
        class = "queue-done", hidden = NA,
        tags$p(
          "No more cases in this round. Unpublished drafts are still",
          "available on their case pages."
        ),
        tags$a(class = "button", href = "../", "Back to the review page")
      ),
      tags$noscript("The review queue needs JavaScript.")
    )
  ),
  scripts = "queue.js"
), "review", "next", "index.html")

message(length(cases), " cases: ", normalizePath(out))
