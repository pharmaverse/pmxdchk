study_data <- function() {
  data.frame(
    ID = 1, ROW = 1:6, EVID = c(0, 1, 0, 0, 1, 0),
    TIME = c(-0.25, 0, 1, 2, 24, 25), NTIME = c(0, 0, 1, 2, 24, 25),
    MDV = c(1, 1, 0, 0, 1, 0), DV = c(0.5, NA, 10, 12, NA, 3),
    BLQ = c(1, 0, 0, 0, 0, 0), LLOQ = 1, CMT = 2, ARM = "A",
    AMT = c(0, 100, 0, 0, 100, 0), RATE = 50, DUR = 2, SS = 0,
    II = 0, ADDL = 0, WT = c(60, 60, 72, 72, 72, 72),
    WTBL = 60, RAW = c(60, NA, 72, NA, NA, NA),
    OCC = c(1, 1, 1, 1, 2, 2), PERIOD = c(1, 1, 1, 1, 2, 2),
    PRE = c("Y", rep("N", 5)), UNIT = "mg", stringsAsFactors = FALSE
  )
}

study_units <- c(
  AMT = "mg", TIME = "h", DUR = "h", WT = "kg",
  DV = "ng/mL", LLOQ = "ng/mL"
)

test_rule <- function(kind, values = "", field = "", unit = "", where = "",
                      group = "", tolerance = 0, data = study_data(),
                      source = NULL, units = study_units, findings = NULL) {
  doc <- "Synthetic test plan"
  p <- propose_study_rule(
    doc, 1, kind, values, field, unit, where,
    group, tolerance
  )
  a <- confirm_study_rules(p, 1, "Tester", doc)
  if (is.null(findings)) findings <- pmxdchk::run_nmpk_checks(data)
  run_enhanced_checks(findings, a, units, source)
}

study_example <- function() {
  read_study_document(
    system.file("examples", "study.txt", package = "pmxdchk.ai")
  )
}
