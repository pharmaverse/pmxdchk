#' Canonical NMPK variable dictionary
#'
#' Maps canonical NONMEM/ADPPK variable names to common aliases (including CDISC
#' ADPPK names) used to auto-guess the variable mapping. Matching is
#' case-insensitive.
#'
#' @return A named list; each element is a character vector of aliases for the
#'   canonical name given by the element's name.
#' @noRd
nmpk_var_dictionary <- function() {
  list(
    ID      = c("ID", "NMID", "USUBJIDN", "SUBJIDN", "USUBJID", "SUBJID"),
    USUBJID = c("USUBJID"),
    TIME    = c("TIME", "AFRLT", "TAFD", "APRLT", "RELTIME"),
    TAD     = c("TAD"),
    NTIME   = c("NTIME", "NFRLT", "NPRLT", "TADNOM"),
    VISIT   = c("VISIT", "AVISIT", "VISITNUM"),
    EVID    = c("EVID"),
    MDV     = c("MDV"),
    DV      = c("DV", "DVOR", "AVAL", "CONC", "CP"),
    AMT     = c("AMT", "DOSEA", "DOSE"),
    YTYPE   = c("YTYPE"),
    CMT     = c("CMT"),
    DRUGID  = c("DRUGID"),
    PLANAMT = c("PLANAMT"),
    RATE    = c("RATE"),
    DUR     = c("DUR"),
    II      = c("II"),
    ADDL    = c("ADDL"),
    SS      = c("SS"),
    DVID    = c("DVID", "PARAMN", "PARAMCD"),
    OCC     = c("OCC", "OCC1"),
    DOSNO   = c("DOSNO", "DOSENO"),
    PERIOD  = c("PERIOD", "APERIOD"),
    STUDYID = c("STUDYID", "STUDYIDN"),
    ROUTE   = c("ROUTE", "ROUTEN"),
    AGE     = c("AGE"),
    WT      = c("WT", "WTBL", "WEIGHT", "BW", "WGT"),
    HT      = c("HT", "HGT"),
    CRCL    = c("CRCL", "CLCR"),
    BMI     = c("BMI", "BMIBL"),
    SEX     = c("SEX", "SEXN"),
    RACE    = c("RACE", "RACEN"),
    BLQ     = c("BLQ", "BLQFL", "BLQFN", "BLQN", "CENS"),
    LLOQ    = c("LLOQ", "ALLOQ", "LLOQN"),
    EXCL    = c("EXCL", "EXCLFL", "EXCLF", "EXCLFN"),
    EXCLRSN = c("EXCLRSN", "EXCLREAS", "EXREAS", "EXCLFCOM", "REASON"),
    ANALYTE = c("ANALYTE", "PARAM", "PARAMCD")
  )
}

#' Human-readable labels for canonical variables
#'
#' Short descriptions shown next to each canonical name in the mapping UI so the
#' role of a variable is clear without knowing NONMEM conventions.
#'
#' @return A named character vector: names are canonical variables, values are
#'   descriptions.
#' @noRd
nmpk_var_labels <- function() {
  c(
    ID      = "Numeric subject identifier used by NONMEM",
    USUBJID = "Unique subject identifier (source)",
    TIME    = "Actual time after first dose",
    TAD     = "Time since dose start (same units as TIME)",
    NTIME   = "Nominal (planned) time",
    VISIT   = "Visit",
    EVID    = "Event type (0 obs, 1 dose, 2 other, 3 reset, 4 reset+dose)",
    MDV     = "Missing dependent variable flag",
    DV      = "Dependent variable (observed concentration)",
    AMT     = "Dose amount",
    YTYPE   = "Observation type for mixed PK/PD inputs",
    CMT     = "Compartment number",
    DRUGID  = "Product key shared by dose and observation",
    PLANAMT = "Reference dose amount (same units as AMT)",
    RATE    = "Infusion rate",
    DUR     = "Infusion duration",
    II      = "Interdose interval",
    ADDL    = "Number of additional doses",
    SS      = "Steady-state flag",
    DVID    = "Observation / analyte identifier",
    OCC     = "Occasion",
    DOSNO   = "Dose number",
    PERIOD  = "Study period",
    STUDYID = "Study identifier",
    ROUTE   = "Route of administration",
    AGE     = "Age",
    WT      = "Body weight",
    HT      = "Height",
    CRCL    = "Creatinine clearance",
    BMI     = "Body mass index",
    SEX     = "Sex",
    RACE    = "Race",
    BLQ     = "Below the limit of quantification (or censoring) flag",
    LLOQ    = "Lower limit of quantification",
    EXCL    = "Exclusion flag",
    EXCLRSN = "Reason for exclusion",
    ANALYTE = "Analyte name"
  )
}

#' Guess the variable mapping of a dataset
#'
#' Matches column names against the canonical NONMEM variables and their common
#' aliases, including CDISC ADPPK names such as `USUBJIDN`, `AFRLT`, and
#' `WTBL`. For each canonical variable, the first alias present in `columns`
#' (case-insensitive) that is not already taken by an earlier canonical
#' variable is used. A leading `#`, written so that NONMEM skips the header
#' line, is ignored. Besides the NONMEM variables, the mapping covers the
#' columns some checks need: `BLQ` (below-the-limit or censoring flag), `LLOQ`,
#' `EXCL` and `EXCLRSN` (exclusion flag and reason), and `ANALYTE` (analyte
#' name). [run_nmpk_checks()] uses this guess when no mapping is given, and
#' the app pre-fills its mapping with it; review it.
#'
#' @param columns Character vector of column names in the dataset.
#' @return A named character vector: names are canonical variables, values the
#'   matched column. Only resolved variables are included.
#' @export
#' @examples
#' guess_mapping(names(adppk_example))
guess_mapping <- function(columns) {
  dict <- nmpk_var_dictionary()
  lower <- tolower(sub("^#", "", columns))
  if (all(c("id", "time", "amt", "y") %in% lower)) {
    dict$DV <- c(dict$DV, "Y")
  }
  out <- character()
  for (canon in names(dict)) {
    for (alias in dict[[canon]]) {
      m <- which(lower == tolower(alias))
      if (length(m) > 0 && !columns[m[1]] %in% out) {
        out[[canon]] <- columns[m[1]]
        break
      }
    }
  }
  out
}
