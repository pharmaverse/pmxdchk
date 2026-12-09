## Builds the benchmark pages of the website: one page per benchmark case with
## a review form, the list of cases, the review page with the status of every
## case, and the review queue.
##
## Usage, from the package root:
##   Rscript dev/make_benchmark.R [output_dir] [reviews.json]
## Preview:  httpuv::runStaticServer("_benchmark")
##
## The cases are those of the test suite (tests/testthat/helper-benchmark.R
## and helper-benchmark-cases.R), one or more for every check of the
## checklist, and each page shows what the installed package makes of its
## case. A review
## is a GitHub discussion titled "Review: <case>", written by the form of the
## page. Reading discussions needs a token, so the site workflow saves them
## to reviews.json before it runs this script; without that file every case
## is shown as not reviewed.

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args) > 0) args[1] else "_benchmark"
reviews_file <- if (length(args) > 1) args[2] else "reviews.json"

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

# ---- Reviews ---------------------------------------------------------------

# One row per published review: the case and the version of it that was
# reviewed (1 when the review does not say), who wrote it, and the decision its
# Overall row states. Anything else in a discussion is left unread.
read_reviews <- function(file) {
  empty <- data.frame(
    case = character(), version = integer(), reviewer = character(),
    decision = character(), created = character(), url = character()
  )
  if (!file.exists(file)) {
    return(empty)
  }
  pages <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  if (!is.null(pages$data)) {
    pages <- list(pages)
  }
  nodes <- unlist(
    lapply(pages, function(page) page$data$repository$discussions$nodes),
    recursive = FALSE
  )
  rows <- lapply(nodes, function(node) {
    case <- regmatches(
      node$title, regexec("^Review: ([a-z0-9-]+)$", node$title)
    )[[1]][2]
    decision <- regmatches(node$body, regexec(
      "\\| \\*\\*Overall\\*\\* \\| (Approve|Not approve) \\|", node$body
    ))[[1]][2]
    version <- regmatches(node$body, regexec(
      "benchmark case, version ([0-9]+)\\.", node$body
    ))[[1]][2]
    login <- node$author$login
    if (is.na(case) || is.na(decision) || is.null(login) ||
      !startsWith(node$url, paste0(repository, "/discussions/"))) {
      return(NULL)
    }
    data.frame(
      case = case, version = if (is.na(version)) 1L else as.integer(version),
      reviewer = login, decision = decision,
      created = node$createdAt, url = node$url
    )
  })
  rbind(empty, do.call(rbind, rows))
}

# A case passes when enough reviewers approve it and nobody disagrees. The
# latest review of each reviewer is the one that counts, and only reviews of
# the current version of the case: a case that was reworked is reviewed again.
case_status <- function(reviews) {
  if (nrow(reviews) == 0) {
    return("Not reviewed")
  }
  reviews <- reviews[order(reviews$created, decreasing = TRUE), ]
  latest <- reviews[!duplicated(tolower(reviews$reviewer)), ]
  if (any(latest$decision == "Not approve")) {
    "Needs rework"
  } else if (nrow(latest) >= required_reviews) {
    "Approved"
  } else {
    "In review"
  }
}

# ---- Cases -----------------------------------------------------------------

reviews <- read_reviews(reviews_file)

run_case <- function(case, under_review = TRUE) {
  findings <- run_nmpk_checks(case$data, dataset = case$id)
  case$results <- attr(findings, "results")
  case$prepared <- attr(findings, "dataset")$data
  case$flagged <- findings$check_id[findings$status %in% c("flag", "error")]
  case$as_expected <- setequal(case$flagged, case$flag) && all(vapply(
    names(case$rows), function(id) {
      setequal(case$results[[id]]$flagged_records$.rowid, case$rows[[id]])
    }, logical(1)
  ))
  case$under_review <- under_review
  case$reviews <- reviews[reviews$case == case$id, ]
  case$current <- case$reviews[case$reviews$version == case$version, ]
  case$status <- if (under_review) case_status(case$current) else "Real data"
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
  if (case$as_expected) {
    "As expected"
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
    lapply(scripts, function(src) tags$script(src = paste0(up, src)))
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
  flagged_rows <- unlist(lapply(case$results[case$flagged], function(r) {
    r$flagged_records$.rowid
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
  ids <- union(case$watch, case$flagged)
  tags$table(
    tags$thead(tags$tr(
      tags$th("Check"), tags$th("Expected"), tags$th("Result"),
      tags$th("What the package says")
    )),
    tags$tbody(lapply(ids, function(id) {
      result <- case$results[[id]]
      tags$tr(
        tags$td(check_label(id)),
        tags$td(if (id %in% case$flag) "flag" else "no flag"),
        tags$td(chip(result$status)),
        tags$td(result$message)
      )
    }))
  )
}

# The names of the inputs must not be those of a property of the form: an
# input named "dataset" would hide the data attributes from the script.
# The published reviews of a case, latest first. A review of an earlier
# version of the case no longer counts and says so.
case_reviews <- function(case) {
  mine <- case$reviews[order(case$reviews$created, decreasing = TRUE), ]
  tagList(
    tags$table(
      tags$thead(tags$tr(
        tags$th("Reviewer"), tags$th("Decision"), tags$th("Date"),
        tags$th("Review")
      )),
      tags$tbody(lapply(seq_len(nrow(mine)), function(i) {
        earlier <- mine$version[i] != case$version
        tags$tr(
          tags$td(mine$reviewer[i]),
          tags$td(
            mine$decision[i],
            if (earlier) {
              tags$span(
                class = "small", paste0(" (version ", mine$version[i], ")")
              )
            }
          ),
          tags$td(substr(mine$created[i], 1, 10)),
          tags$td(tags$a(href = mine$url[i], "Discussion"))
        )
      }))
    ),
    if (any(mine$version != case$version)) {
      tags$p(
        class = "small",
        "The case was reworked after the reviews of an earlier version.",
        "They are kept and do not count for its status."
      )
    }
  )
}

checklist_item <- function(id) {
  item <- catalogue[match(id, catalogue$check_id), ]
  tagList(
    tags$p(
      tags$code(id), " ", tags$strong(item$title), " ",
      tags$span(class = "small", paste0("Severity: ", item$severity))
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
      if (length(case$flag) > 0) {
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
      "Drafts save automatically in this browser. Submitting opens GitHub",
      "with your review filled in and moves this page to the next case. On",
      "GitHub, select Start discussion to publish the review under your",
      "account, then close that browser tab. Leave the discussion itself",
      "open: it is where the case is talked about. Skip a case you cannot",
      "judge."
    ),
    tags$p(class = "review-feedback", hidden = NA),
    tags$div(
      class = "review-prepared", hidden = NA,
      tags$textarea(readonly = NA),
      tags$a(class = "button", href = paste0("review/next/?after=", case$id),
             "Next case")
    ),
    tags$div(
      class = "review-actions",
      tags$button(type = "button", class = "review-skip", "Skip"),
      tags$button(type = "submit", class = "primary", "Submit and next")
    )
  )
}

case_page <- function(case) {
  n_reviews <- nrow(case$reviews)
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
          class = "stat", tags$b(length(unique(case$data$ID))),
          tags$span("subjects")
        ),
        tags$div(
          class = "stat", tags$b(format(nrow(case$data), big.mark = ",")),
          tags$span("records")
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
        tags$h2("Summary", chip(case$status)),
        tags$p(case$about),
        if (n_reviews > 0) case_reviews(case)
      ),
      tags$section(
        class = "panel", id = "checklist",
        tags$h2("Checklist item"),
        checklist_item(case$check)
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
          case_records(case)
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
          } else if (length(case$flag) > 0) {
            "Every check that flags this dataset is listed. No other may flag."
          } else {
            paste(
              "No check may flag this dataset. The checks listed are the",
              "ones most likely to take it for an error."
            )
          }
        ),
        case_outcome(case),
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
        tags$td(if (case$under_review) chip(case$status))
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
        tags$td(chip(case$status))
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
  must_not <- count(lapply(under_review, function(case) {
    setdiff(case$watch, case$flag)
  }))
  tags$table(
    tags$thead(tags$tr(
      tags$th("Check"), tags$th("Cases it must flag"),
      tags$th("Cases it must not flag")
    )),
    tags$tbody(lapply(seq_len(nrow(checks)), function(i) {
      tags$tr(
        tags$td(check_label(checks$check_id[i])),
        tags$td(must_flag[i]), tags$td(must_not[i])
      )
    }))
  )
}

# ---- Pages -----------------------------------------------------------------

unlink(out, recursive = TRUE)
dir.create(out, recursive = TRUE)
file.copy(
  file.path("dev", "benchmark", c("style.css", "review.js", "queue.js")), out
)

for (case in cases) {
  write_page(case_page(case), paste0(case$id, ".html"))
}

n_expected <- sum(vapply(under_review, function(c) c$as_expected, logical(1)))
n_gaps <- sum(vapply(under_review, function(case) {
  !case$as_expected && !is.null(case$gap)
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
        "The cases are constructed, so each needs the judgment of someone",
        "who works with population PK data. ",
        tags$a(class = "button primary", href = "review/", "Review the cases")
      )
    ),
    lapply(names(domains), function(domain) {
      tags$section(
        class = "panel", id = domain,
        tags$h2(domains[[domain]]),
        domain_table(domain)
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
      case_table(Filter(function(case) !case$under_review, cases))
    ),
    tags$section(
      class = "panel",
      tags$h2("Coverage"),
      tags$p(
        class = "small", "A check with 0 in both columns has no case yet."
      ),
      coverage_table()
    )
  )
), "index.html")

latest <- reviews[order(reviews$created, decreasing = TRUE), ]
reviewers <- lapply(
  split(reviews, tolower(reviews$reviewer)),
  function(mine) {
    tags$tr(
      tags$td(tags$a(
        href = paste0("https://github.com/", mine$reviewer[1]),
        mine$reviewer[1]
      )),
      tags$td(length(unique(mine$case))), tags$td(nrow(mine)),
      tags$td(sum(mine$decision == "Approve")),
      tags$td(sum(mine$decision == "Not approve"))
    )
  }
)
statuses <- vapply(under_review, function(case) case$status, character(1))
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
            class = "stat", tags$b(sum(statuses == status)), tags$span(status)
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
          "Select Submit and next. In the GitHub tab, select Start",
          "discussion, then close that browser tab. Leave the discussion",
          "itself open."
        ),
        tags$li("Select Skip for a case you cannot judge.")
      ),
      tags$p(
        "Reviews are public discussions named ",
        tags$code("Review: <case>"), " in the ",
        tags$a(href = paste0(repository, "/discussions"), "Discussions"),
        " of the repository. A case passes when ", required_reviews,
        " reviewers approve it and nobody disagrees. The status below is",
        "read from the discussions each time the website is built, a few",
        "minutes after a review is published."
      ),
      tags$h2("After a review"),
      tags$p(
        "The discussion of a review stays open, and the case is talked",
        "about there. A case that a reviewer does not approve is reworked",
        "and gets a new version. Its earlier reviews are kept and no longer",
        "count, and Start reviewing offers the new version to its earlier",
        "reviewers first. To change your mind about a case that was not",
        "reworked, open it from the status table and submit the form again:",
        "your latest review is the one that counts."
      )
    ),
    tags$section(
      class = "panel",
      tags$h2("Reviewers"),
      if (length(reviewers) == 0) {
        tags$p(class = "small", "No review has been published yet.")
      } else {
        tags$table(
          tags$thead(tags$tr(
            tags$th("Reviewer"), tags$th("Cases reviewed"),
            tags$th("Reviews"), tags$th("Approve"), tags$th("Not approve")
          )),
          tags$tbody(reviewers)
        )
      }
    ),
    tags$section(
      class = "panel",
      tags$h2("Status"),
      case_table(under_review, up = "../")
    )
  )
), "review", "index.html")

queue <- lapply(under_review, function(case) {
  list(
    id = case$id, version = case$version, status = case$status,
    reviewers = as.list(unique(tolower(case$current$reviewer))),
    earlier = as.list(setdiff(
      unique(tolower(case$reviews$reviewer)),
      tolower(case$current$reviewer)
    ))
  )
})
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
          "There is no case left for you to review. Thank you for every",
          "review."
        ),
        tags$a(class = "button", href = "../", "Back to the review page")
      ),
      tags$noscript("The review queue needs JavaScript.")
    )
  ),
  tags$script(
    id = "queue-data", type = "application/json",
    HTML(jsonlite::toJSON(queue, auto_unbox = TRUE))
  ),
  scripts = "queue.js"
), "review", "next", "index.html")

message(
  length(cases), " cases, ", nrow(reviews), " published reviews: ",
  normalizePath(out)
)
