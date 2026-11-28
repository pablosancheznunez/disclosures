# Heading patterns are Perl regular expressions, matched case-insensitively
# against the start of a line once numbering and markdown marks are removed.
# \x{..} escapes keep the source ASCII.
heading_patterns <- c(
  data_availability = paste0(
    "(?:data(?: and (?:code|materials?|software))? (?:availability|accessibility|access|sharing)",
    "(?: and (?:code|materials?))?(?: statements?| policy)?|",
    "availability of (?:the )?data(?: and (?:materials?|code))?|",
    "open data(?: statement)?|research data(?: availability)?|",
    "disponibilidad de (?:los )?datos(?: y (?:materiales|c\\x{f3}digo))?|datos abiertos)"),
  code_availability = paste0(
    "(?:(?:code|software)(?: and data)? availability(?: statement)?|availability of (?:the )?(?:code|software)|",
    "disponibilidad del c\\x{f3}digo)"),
  funding = paste0(
    "(?:funding(?! acquisition)(?: (?:information|statement|sources?|details|declaration))?|",
    "sources? of funding|financial (?:support|disclosure)|grant (?:information|support)|",
    "financiaci\\x{f3}n|financiamiento|fuentes? de financiaci\\x{f3}n)"),
  competing_interests = paste0(
    "(?:(?:declaration|disclosure|statement) of (?:competing |conflicting )?interests?|",
    "(?:declaration of |disclosure of |statement of )?(?:competing|conflicting) interests?(?: statement)?|",
    "(?:declaration of |disclosure of )?conflicts? of interests?(?: statement| disclosure)?|",
    "disclosure statement|conflictos? de inter(?:\\x{e9}s|eses)|declaraci\\x{f3}n de intereses)"),
  ai_use = paste0(
    "(?:declaration of (?:generative )?(?:ai|artificial intelligence)[^:]{0,80}|",
    "(?:generative )?(?:ai|artificial intelligence|genai)(?: use| usage| tools?)? ",
    "(?:statement|declaration|disclosure)|",
    "use of (?:generative )?(?:ai|artificial intelligence|large language models?)[^:]{0,60}|",
    "declaraci\\x{f3}n (?:de|sobre el) uso de (?:la )?(?:ia|inteligencia artificial)[^:]{0,40}|",
    "uso de (?:la )?(?:ia|inteligencia artificial)(?: generativa)?)"),
  author_contributions = paste0(
    "(?:credit authorship contribution statement|(?:credit )?author(?:ship)? contributions?(?: statement)?|",
    "contributions? of (?:the )?authors|contributor(?:ship)? statement|",
    "contribuci\\x{f3}n de (?:los |las )?autor(?:es|as)|contribuciones de (?:los )?autores)"),
  ethics = paste0(
    "(?:ethics(?: approval| statement| declarations?| committee approval)?|",
    "ethical (?:approval|statement|considerations|standards)|",
    "institutional review board(?: statement)?|informed consent(?: statement)?|",
    "consent to participate|aprobaci\\x{f3}n \\x{e9}tica|consideraciones \\x{e9}ticas|consentimiento informado)")
)

# Headings that end a statement without starting one.
stop_pattern <- paste0(
  "(?:references?|bibliography|literature cited|works cited|acknowledge?ments?|appendi(?:x|ces)|",
  "supplementary (?:material|materials|information|data)|supporting information|abstract|keywords|",
  "introduction|background|methods?|materials and methods|results|discussion|conclusions?|",
  "author information|additional information|notes|footnotes|figures?|tables?|declarations|",
  "orcid|corresponding author|referencias|bibliograf\\x{ed}a|agradecimientos|anexos?|resumen|",
  "palabras clave|introducci\\x{f3}n|m\\x{e9}todos?|resultados|discusi\\x{f3}n|conclusi\\x{f3}n(?:es)?)"
)

# Words that typically open a statement when a PDF loses the colon after
# the heading ("Funding This work was supported ...").
opener <- paste0("(?=(?:This|The|These|We|Our|No|None|All|Authors?|Data|Research|Funding|Code|",
                 "Este|Esta|Estos|Los|Las|La|El|No|Todos)\\b)")

#' Statement types and the heading rules that locate them
#'
#' @return A data frame with one row per statement type: `type` and the
#'   `pattern` (Perl regular expression, case-insensitive) matched at the
#'   start of a heading line. Pass a modified copy to [extract_statements()]
#'   to change or extend the rules.
#' @export
#' @examples
#' statement_patterns()$type
statement_patterns <- function() {
  data.frame(type = names(heading_patterns), pattern = unname(heading_patterns),
             stringsAsFactors = FALSE)
}

#' @rdname statement_patterns
#' @return `statement_types()` returns the names of the statement types.
#' @export
statement_types <- function() names(heading_patterns)

normalise_heading <- function(x) {
  x <- gsub("[*_#]+", "", x)
  x <- sub("^\\s*(?:\\d+(?:\\.\\d+)*\\.?|[IVXivx]+\\.|[A-Z]\\.)\\s+", "", x, perl = TRUE)
  trimws(x)
}

n_words <- function(x) lengths(regmatches(x, gregexpr("\\S+", x)))

match_heading <- function(line, patterns) {
  if (!nzchar(line)) return(NULL)
  clean <- normalise_heading(line)
  for (k in seq_len(nrow(patterns))) {
    pat <- patterns$pattern[k]
    re <- paste0("^(?:", pat, ")\\s*(?:[:.|\u2013\u2014-]+\\s*(.*)|$)")
    m <- regmatches(clean, regexec(re, clean, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(m)) {
      rest <- trimws(m[length(m)])
      # A long line ending in a full stop is a sentence, not a heading.
      sentence_like <- n_words(clean) > 15L || (grepl("\\.$", clean) && n_words(clean) > 6L)
      if (!nzchar(rest) && sentence_like) next
      return(list(type = patterns$type[k], rest = rest))
    }
    re2 <- paste0("^(?i:", pat, ")\\s+", opener, "(.*)$")
    m <- regmatches(clean, regexec(re2, clean, perl = TRUE))[[1]]
    if (length(m)) return(list(type = patterns$type[k], rest = trimws(m[length(m)])))
  }
  NULL
}

is_stop_heading <- function(line) {
  clean <- normalise_heading(line)
  nzchar(clean) && n_words(clean) <= 8L &&
    grepl(paste0("^", stop_pattern, "\\s*(?:[:.]\\s*)?$"), clean, perl = TRUE, ignore.case = TRUE)
}

split_lines <- function(text) {
  lines <- unlist(strsplit(text, "\n", fixed = TRUE))
  trimws(gsub("[ \t\r]+", " ", lines))
}

extract_one <- function(text, patterns, max_paragraphs, max_chars) {
  empty <- data.frame(type = character(0), heading = character(0), statement = character(0),
                      line = integer(0), stringsAsFactors = FALSE)
  if (is.na(text) || !nzchar(trimws(text))) return(empty)
  lines <- split_lines(text)
  heads <- lapply(lines, match_heading, patterns = patterns)
  stops <- vapply(lines, is_stop_heading, logical(1), USE.NAMES = FALSE)
  rows <- list()
  for (i in which(!vapply(heads, is.null, logical(1)))) {
    h <- heads[[i]]
    body <- if (nzchar(h$rest)) h$rest else character(0)
    para <- length(body)
    prev_blank <- FALSE
    j <- i + 1L
    while (j <= length(lines)) {
      if (!is.null(heads[[j]]) || stops[j]) break
      if (lines[j] == "") {
        prev_blank <- TRUE
        j <- j + 1L
        next
      }
      if (para == 0L || prev_blank) para <- para + 1L
      if (para > max_paragraphs || sum(nchar(body)) > max_chars) break
      body <- c(body, lines[j])
      prev_blank <- FALSE
      j <- j + 1L
    }
    statement <- trimws(paste(body, collapse = " "))
    if (!nzchar(statement)) next
    rows[[length(rows) + 1L]] <- data.frame(type = h$type, heading = lines[i], statement = statement,
                                            line = i, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

doc_ids <- function(x, doc_id) {
  if (!is.null(doc_id)) {
    if (length(doc_id) != length(x)) stop("`doc_id` must have the same length as `x`.", call. = FALSE)
    return(as.character(doc_id))
  }
  if (!is.null(names(x)) && all(nzchar(names(x)))) return(names(x))
  as.character(seq_along(x))
}

#' Extract disclosure statements from full texts
#'
#' Finds the headings that introduce disclosure statements (for example
#' "Data availability statement", "Funding", "Conflicts of interest",
#' "Declaration of generative AI ...", "CRediT authorship contribution
#' statement", "Ethics approval") and returns the text that follows each one,
#' up to the next heading. Inline forms such as "Funding: This work was ..."
#' are recognised too. English and Spanish headings are covered.
#'
#' @param x Character vector of full texts, one element per article (see
#'   [read_fulltext()]).
#' @param types Statement types to extract; see [statement_types()].
#' @param doc_id Optional identifiers, one per element of `x`. Defaults to
#'   the names of `x`, or to positions.
#' @param patterns Heading rules, as returned by [statement_patterns()].
#' @param max_paragraphs Maximum number of paragraphs taken after a heading.
#' @param max_chars Approximate maximum length of a statement, which keeps
#'   PDF texts without paragraph breaks from running on.
#' @return A data frame with one row per statement found: `doc_id`, `type`,
#'   `heading` (the line where it was found), `statement` and `line`.
#'   Articles without any statement have no rows.
#' @export
#' @examples
#' txt <- paste(
#'   "Results", "Effects were small.", "",
#'   "Data availability statement",
#'   "The data are openly available in Zenodo at https://doi.org/10.5281/zenodo.1234567.",
#'   "", "Funding: This work was supported by the Agencia Estatal de Investigacion.",
#'   "", "References", "Smith J (2020).", sep = "\n")
#' extract_statements(txt)
extract_statements <- function(x, types = statement_types(), doc_id = NULL,
                               patterns = statement_patterns(), max_paragraphs = 1L,
                               max_chars = 3000L) {
  x <- as.character(x)
  ids <- doc_ids(x, doc_id)
  bad <- setdiff(types, patterns$type)
  if (length(bad)) stop("Unknown statement type(s): ", paste(bad, collapse = ", "), call. = FALSE)
  patterns <- patterns[patterns$type %in% types, , drop = FALSE]
  out <- lapply(seq_along(x), function(i) {
    r <- extract_one(x[i], patterns, max_paragraphs, max_chars)
    if (nrow(r)) cbind(doc_id = ids[i], r, stringsAsFactors = FALSE) else NULL
  })
  out <- do.call(rbind, out)
  if (is.null(out)) {
    out <- data.frame(doc_id = character(0), type = character(0), heading = character(0),
                      statement = character(0), line = integer(0), stringsAsFactors = FALSE)
  }
  rownames(out) <- NULL
  out
}
