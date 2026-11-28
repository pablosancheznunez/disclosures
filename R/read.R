#' Read the full text of an article
#'
#' Reads plain text (`.txt`, `.md`), HTML (`.html`, `.htm`), JATS or other XML
#' (`.xml`, `.nxml`), Word (`.docx`) and PDF (`.pdf`) files into a single
#' character string, keeping one line per paragraph or heading so that
#' [extract_statements()] can find section boundaries. Reading PDF files
#' needs the 'pdftools' package.
#'
#' @param path Path to the file.
#' @param encoding Encoding of text, HTML and XML files.
#' @return A character string.
#' @export
#' @examples
#' f <- system.file("extdata", "example_article.txt", package = "disclosures")
#' txt <- read_fulltext(f)
#' substr(txt, 1, 80)
read_fulltext <- function(path, encoding = "UTF-8") {
  if (length(path) != 1L || !file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  ext <- tolower(tools::file_ext(path))
  lines <- switch(ext,
    txt = , md = , text = read_lines(path, encoding),
    html = , htm = , xml = , nxml = strip_markup(paste(read_lines(path, encoding), collapse = "\n")),
    docx = read_docx(path),
    pdf = read_pdf(path),
    stop("Unsupported file type: .", ext, call. = FALSE)
  )
  paste(lines, collapse = "\n")
}

read_lines <- function(path, encoding) {
  con <- file(path, encoding = encoding)
  on.exit(close(con))
  readLines(con, warn = FALSE)
}

unescape_entities <- function(x) {
  x <- gsub("&nbsp;|&#160;|&#xa0;", " ", x, ignore.case = TRUE)
  num <- gregexpr("&#[0-9]+;", x)
  regmatches(x, num) <- lapply(regmatches(x, num), function(m) {
    vapply(as.integer(gsub("[&#;]", "", m)), intToUtf8, character(1))
  })
  hex <- gregexpr("&#x[0-9a-fA-F]+;", x)
  regmatches(x, hex) <- lapply(regmatches(x, hex), function(m) {
    vapply(strtoi(gsub("&#x|;", "", m), 16L), intToUtf8, character(1))
  })
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;|&#39;", "'", x)
  gsub("&amp;", "&", x, fixed = TRUE)
}

block_tags <- paste0("p|div|sec|title|h[1-6]|br|li|tr|td|th|caption|label|",
                     "fn|notes|ack|back|section|article|header|footer|table|ul|ol")

strip_markup <- function(x) {
  x <- gsub("<(script|style)[^>]*>.*?</\\1>", " ", x, perl = TRUE, ignore.case = TRUE)
  x <- gsub("<!--.*?-->", " ", x, perl = TRUE)
  x <- gsub(paste0("</?(", block_tags, ")(\\s[^>]*)?/?>"), "\n", x, perl = TRUE, ignore.case = TRUE)
  x <- gsub("<[^>]+>", "", x, perl = TRUE)
  x <- unescape_entities(x)
  lines <- trimws(gsub("[ \t\r]+", " ", unlist(strsplit(x, "\n", fixed = TRUE))))
  collapse_blank(lines)
}

collapse_blank <- function(lines) {
  keep <- !(lines == "" & c(TRUE, lines[-length(lines)] == ""))
  lines[keep]
}

read_docx <- function(path) {
  tmp <- tempfile("docx")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  ok <- tryCatch({
    utils::unzip(path, files = "word/document.xml", exdir = tmp)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  xml_file <- file.path(tmp, "word", "document.xml")
  if (!ok || !file.exists(xml_file)) stop("Not a readable .docx file: ", path, call. = FALSE)
  x <- paste(read_lines(xml_file, "UTF-8"), collapse = "")
  x <- gsub("<w:tab/>", " ", x, fixed = TRUE)
  x <- gsub("</w:p>", "\n\n", x, fixed = TRUE)
  x <- gsub("<[^>]+>", "", x, perl = TRUE)
  x <- unescape_entities(x)
  collapse_blank(trimws(unlist(strsplit(x, "\n", fixed = TRUE))))
}

read_pdf <- function(path) {
  if (!requireNamespace("pdftools", quietly = TRUE)) {
    stop("Reading PDF files needs the 'pdftools' package.", call. = FALSE)
  }
  pages <- pdftools::pdf_text(path)
  lines <- trimws(unlist(strsplit(pages, "\n", fixed = TRUE)))
  collapse_blank(gsub("\\s{2,}", " ", lines))
}
