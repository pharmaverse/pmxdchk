#' Parse a structured study dictionary locally
#'
#' `r lifecycle::badge("experimental")`
#'
#' Reads column headers, never narrative derivations or formulas. The
#' Variables table needs Variable (or Variable Name) and at least one of
#' Data Type (or Type), Length and Order (or Position). Dataset is optional
#' for a single table. Datasets can supply Dataset and Key Variables.
#' Character limits are counts of characters, not bytes. Numeric types
#' describe storage, including numeric SAS dates, not integer semantics.
#' No provider is used and no proposal is automatically approved.
#'
#' @param spec Local CSV, TSV or XLSX path, or a variables data frame.
#' @param dataset One declared dataset name. Omit to discover available
#'   names. A single dataset is selected automatically.
#' @param datasets Optional data frame of dataset keys. For XLSX, defaults
#'   to the Datasets worksheet if present.
#' @param sheet Optional XLSX variables worksheet name. Defaults to Variables
#'   or the only sheet in a single-sheet workbook.
#' @param format File extension override for temporary upload paths.
#' @return A list with available `datasets`, the selected `dataset`,
#'   `document` (normalized metadata rows), unapproved `proposals` for
#'   [confirm_study_rules()] and `review` (unresolved rows and reasons).
#'   With multiple datasets and no selection, no rules are proposed.
#' @export
#' @examples
#' vars <- data.frame(
#'   Variable = c("ID", "ARM"), Type = c("num", "text"),
#'   Length = c(8, 12)
#' )
#' batch <- parse_data_spec(vars)
#' batch$proposals
parse_data_spec <- function(spec, dataset = NULL, datasets = NULL, sheet = NULL,
                            format = NULL) {
  tables <- spec_tables(spec, datasets, sheet, format)
  spec_batch(tables, dataset)
}

#' @noRd
read_spec_text <- function(file, format) {
  tab <- suppressWarnings(readr::read_delim(
    file,
    delim = if (format == "tsv") "\t" else ",",
    col_types = readr::cols(.default = readr::col_character()),
    na = character(), name_repair = "minimal", progress = FALSE,
    show_col_types = FALSE, skip_empty_rows = FALSE
  ))
  if (nrow(readr::problems(tab))) stop("Malformed specification table.")
  tab
}

#' @noRd
spec_tables <- function(spec, datasets = NULL, sheet = NULL, format = NULL) {
  label <- "Variables"
  if (!is.data.frame(spec)) {
    if (is.null(format)) format <- tools::file_ext(spec)
    format <- tolower(format)
    check_document_file(spec, format)
    if (format == "xlsx") {
      need_reader("readxl")
      sheets <- readxl::excel_sheets(spec)
      read_sheet <- function(name) {
        readxl::read_excel(spec,
          sheet = name, col_types = "text",
          .name_repair = "minimal", progress = FALSE
        )
      }
      if (is.null(sheet)) {
        sheet <- if (length(sheets) == 1L) sheets else "Variables"
      }
      label <- sheets[match(tolower(sheet), tolower(sheets))]
      if (!one_string(label)) stop("Choose the variables worksheet.")
      if (is.null(datasets) && "datasets" %in% tolower(sheets)) {
        datasets <- read_sheet(sheets[match("datasets", tolower(sheets))])
      }
      spec <- read_sheet(label)
    } else if (format %in% c("csv", "tsv")) {
      spec <- read_spec_text(spec, format)
    } else {
      stop("Use a local XLSX, CSV or TSV specification.")
    }
  }
  variables <- spec_columns(spec, keys = FALSE)
  if (!is.null(datasets)) datasets <- spec_columns(datasets, keys = TRUE)
  list(variables = variables, datasets = datasets, label = label)
}

#' @noRd
spec_columns <- function(x, keys) {
  if (!is.data.frame(x) || !nrow(x) || nrow(x) > 50000L) {
    stop("Expected a nonempty dictionary with up to 50,000 rows.")
  }
  headers <- tolower(gsub("[ ._-]", "", names(x)))
  fields <- if (keys) {
    list(Dataset = "dataset", Key = c("keyvariables", "keyvariable"))
  } else {
    list(
      Dataset = "dataset", Variable = c("variable", "variablename"),
      Type = c("datatype", "type"), Length = "length",
      Order = c("order", "position")
    )
  }
  columns <- lapply(fields, function(options) {
    i <- which(headers %in% options)
    if (length(i) > 1L) stop("Ambiguous dictionary headers.")
    if (!length(i)) {
      return(NULL)
    }
    value <- trimws(as.character(x[[i]]))
    value[is.na(value)] <- ""
    value
  })
  out <- as.data.frame(Filter(Negate(is.null), columns))
  if (keys && !"Dataset" %in% names(out)) stop("Missing Dataset header.")
  if (!keys && (!"Variable" %in% names(out) ||
                  !any(c("Type", "Length", "Order") %in% names(out)))) {
    stop("Expected Variable and Data Type, Length or Order headers.")
  }
  out
}

#' @noRd
spec_batch <- function(tables, dataset = NULL) {
  v <- tables$variables
  sets <- tables$datasets
  available <- unique(v$Dataset)
  if (length(available) && any(!nzchar(available))) {
    stop("Missing dataset name.")
  }
  if (is.null(dataset) && length(available) > 1L) {
    return(list(
      datasets = available, dataset = NULL, document = NULL,
      proposals = data.frame(), review = data.frame()
    ))
  }
  if (is.null(dataset) && length(available)) dataset <- available[1]
  if (!is.null(dataset) && (!one_string(dataset) || !dataset %in% available)) {
    stop("Select a declared dataset.")
  }
  rows <- if (is.null(dataset)) {
    seq_len(nrow(v))
  } else {
    which(v$Dataset == dataset)
  }
  if (length(rows) > 500L) stop("Select at most 500 variables.")
  v <- v[rows, , drop = FALSE]
  key_rows <- integer()
  if (!is.null(dataset)) key_rows <- which(sets$Dataset == dataset)
  row_text <- function(x) {
    apply(x, 1, function(row) paste(names(x), row, sep = "=", collapse = " | "))
  }
  text <- row_text(v)
  locations <- paste(tables$label, "imported row", rows + 1L)
  if (length(key_rows)) {
    text <- c(text, row_text(sets[key_rows, , drop = FALSE]))
    locations <- c(locations, paste("Datasets imported row", key_rows + 1L))
  }
  lines <- document_lines(unname(text), locations)
  result <- spec_rules(v, lines, sets$Key[key_rows])
  if (!is.null(sets) && !length(key_rows)) {
    result$review <- rbind(result$review, review_lines(
      lines, 1L, "No matching dataset key declaration. Verify dataset names."
    ))
  }
  list(
    datasets = available, dataset = dataset, document = lines,
    proposals = result$proposals, review = result$review
  )
}
