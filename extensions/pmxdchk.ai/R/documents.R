#' Read a study document locally
#'
#' `r lifecycle::badge("experimental")`
#'
#' Only local text is extracted. No macros, formulas, attachments or links are
#' run. Scanned documents without a text layer require prior transcription.
#' Inspect extracted text for page breaks, tables and layout before selecting
#' lines. File names are not included in model input.
#'
#' @param path Local TXT, Markdown, delimited text, PDF, DOCX or XLSX file.
#' @param sheet Worksheet name or 1-based index for XLSX (default: first).
#' @param format File extension, normally inferred from `path`.
#' @return A data frame with stable line numbers, source locations and text.
#'   Pass a subset of rows to [extract_study_rules()] for a bounded excerpt.
#' @export
#' @examples
#' path <- system.file("examples", "study.txt", package = "pmxdchk.ai")
#' read_study_document(path)
read_study_document <- function(path, sheet = 1L,
                                format = tools::file_ext(path)) {
  format <- tolower(format)
  check_document_file(path, format)
  if (format == "pdf") {
    need_reader("pdftools")
    pages <- pdftools::pdf_text(path)
    lines <- strsplit(pages, "\n", fixed = TRUE)
    location <- paste("Page", rep(seq_along(lines), lengths(lines)))
    text <- unlist(lines, use.names = FALSE)
  } else if (format == "docx") {
    need_reader("xml2")
    con <- unz(path, "word/document.xml", open = "rb")
    on.exit(close(con))
    xml <- xml2::read_xml(readBin(con, "raw", n = 50 * 1024^2),
      options = c("NONET", "NOBLANKS")
    )
    ns <- xml2::xml_ns(xml)
    paragraphs <- xml2::xml_find_all(xml, ".//w:body//w:p", ns)
    text <- vapply(paragraphs, function(node) {
      runs <- xml2::xml_find_all(node, ".//w:t", ns)
      paste(xml2::xml_text(runs), collapse = "")
    }, character(1))
    location <- paste("Paragraph", seq_along(text))
  } else if (format == "xlsx") {
    need_reader("readxl")
    tab <- readxl::read_excel(
      path,
      sheet = sheet, col_names = FALSE, col_types = "text",
      .name_repair = "minimal", progress = FALSE
    )
    text <- apply(tab, 1, function(row) {
      row[is.na(row)] <- ""
      paste(row, collapse = " | ")
    })
    location <- paste("Sheet", sheet, "imported row", seq_along(text))
  } else if (format %in% c("txt", "md", "csv", "tsv")) {
    text <- readLines(path, warn = FALSE, encoding = "UTF-8")
    location <- paste("Line", seq_along(text))
  } else {
    stop("Unsupported file type.")
  }
  document_lines(text, location)
}

#' @noRd
check_document_file <- function(path, format) {
  if (!one_string(path) || !file.exists(path) || dir.exists(path) ||
        file.size(path) > 10 * 1024^2) {
    stop("Choose a local study document up to 10 MB.")
  }
  if (format %in% c("docx", "xlsx")) {
    entries <- utils::unzip(path, list = TRUE)
    if (nrow(entries) > 2000L || sum(entries$Length) > 50 * 1024^2) {
      stop("Office archive is too large.")
    }
  }
}

#' @noRd
need_reader <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Install the optional ", package, " package to read this format.")
  }
}

#' @noRd
document_lines <- function(text, location = NULL) {
  if (is.data.frame(text)) {
    if (!all(c("line", "location", "text") %in% names(text)) ||
          !is.numeric(text$line) || anyDuplicated(text$line) ||
          !all(is.finite(text$line) & text$line > 0 & text$line %% 1 == 0) ||
          !is.character(text$location) || !is.character(text$text)) {
      stop("Supply the original text and line numbers.")
    }
    result <- data.frame(
      line = text$line, location = text$location, text = text$text
    )
  } else {
    if (!is.character(text)) stop("A study document needs readable text.")
    if (is.null(location)) {
      text <- unlist(strsplit(text, "\n", fixed = TRUE), use.names = FALSE)
      location <- paste("Line", seq_along(text))
    }
    result <- data.frame(
      line = seq_along(text), location = location, text = trimws(text)
    )
  }
  if (!nrow(result) || !any(nzchar(trimws(result$text))) ||
        anyNA(result) || !all(validUTF8(result$text)) ||
        sum(nchar(result$text, type = "bytes")) > 5000000) {
    stop("Expected readable UTF-8 text, at most 5 MB after extraction.")
  }
  result
}

#' @noRd
excerpt <- function(document) {
  lines <- document_lines(document)
  if (nrow(lines) > 300L || sum(nchar(lines$text)) > 20000L) {
    stop("Select an excerpt of at most 300 lines and 20,000 characters.")
  }
  # Locations may contain private worksheet names. Only line and text travel.
  data.frame(line = as.integer(lines$line), text = as.character(lines$text))
}
