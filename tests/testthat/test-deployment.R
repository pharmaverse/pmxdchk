test_that("the three deployment modes expose only their own controls", {
  previous <- shiny::resourcePaths()
  on.exit({
    if (!"www" %in% names(previous)) {
      shiny::removeResourcePath("www")
    } else {
      shiny::addResourcePath("www", previous[["www"]])
    }
  })
  preview <- list(mode = "preview", review = identity)
  offline <- list(
    mode = "mock", review = identity,
    workspace_ui = function(id) shiny::div(id = paste0(id, "-fixture"))
  )
  core <- as.character(app_ui(NULL))
  demo <- as.character(app_ui(NULL, preview))
  local <- as.character(app_ui(NULL, offline))
  for (page in list(core, demo, local)) {
    expect_match(page, "upload-example_issues")
    expect_match(page, "settings-predose_cmax_frac")
    expect_match(page, "Check library")
    expect_match(page, "Report")
  }
  for (page in list(core, demo)) {
    expect_false(grepl("assistant_enabled|Enhanced QC|Review finding", page))
  }
  expect_false(grepl("findings-assistant-review", core))
  expect_match(demo, "Show example")
  expect_match(local, "assistant_enabled")
  expect_match(local, "enhanced-fixture")
  expect_match(local, "Enhanced QC")
  expect_false(grepl("Show example", local))
})

test_that("the demo rebuilds the package catalogue and prerequisite order", {
  original <- check_registry()
  on.exit(the$registry <- original)
  catalogue <- check_catalogue()
  register_builtin_checks()
  expect_identical(check_catalogue(), catalogue)
  registry <- check_registry()
  ordered <- names(order_checks(registry))
  expect_setequal(ordered, catalogue$check_id)
  expect_identical(anyDuplicated(ordered), 0L)
  for (id in ordered) {
    entry <- registry[[id]]
    earlier <- ordered[seq_len(match(id, ordered) - 1L)]
    expect_true(all(entry$requires %in% earlier), info = id)
    expect_true(is.function(entry$fn), info = id)
  }
})
