split_sentences <- function(text) {
  if (is.na(text) || !nzchar(trimws(text))) return(character(0))
  s <- unlist(strsplit(text, "(?<=[.!?;])\\s+(?=[A-Z(\\[\\x{c1}\\x{c9}\\x{cd}\\x{d3}\\x{da}\\x{d1}])",
                       perl = TRUE))
  s <- trimws(s)
  s[nzchar(s)]
}

hits <- function(pattern, x) grepl(pattern, x, ignore.case = TRUE, perl = TRUE)

# First sentence of `sentences` matching `pattern`, or NA.
first_hit <- function(pattern, sentences) {
  h <- sentences[hits(pattern, sentences)]
  if (length(h)) h[1] else NA_character_
}

collapse <- function(x) {
  x <- unique(x[!is.na(x) & nzchar(x)])
  if (length(x)) paste(x, collapse = "; ") else NA_character_
}

check_statements <- function(statement) {
  if (!is.character(statement) && !all(is.na(statement))) {
    stop("`statement` must be a character vector.", call. = FALSE)
  }
  as.character(statement)
}
