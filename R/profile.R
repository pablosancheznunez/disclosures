#' Disclosure profile of a set of articles
#'
#' Extracts every disclosure statement with [extract_statements()], codes it
#' with the classifiers of the package and returns one row per article,
#' ready for corpus-level analysis.
#'
#' @param x Character vector of full texts, one element per article.
#' @param doc_id Optional identifiers, one per article.
#' @param check_links Passed to [detect_repositories()].
#' @param ... Further arguments passed to [extract_statements()].
#' @return A data frame with one row per article: `doc_id`; one logical
#'   `has_<type>` column per statement type; `data_availability`
#'   (category from [classify_data_availability()]); `repositories` and
#'   `n_repository_links`; `funded`, `funders` and `grant_ids` (from
#'   [detect_funding()]); `competing_interests` (from
#'   [classify_competing_interests()]); `n_credit_roles` and `uses_credit`
#'   (from [detect_credit_roles()]); and `rules_version`. When an article has
#'   several statements of one type, they are joined before coding.
#' @export
#' @examples
#' f <- system.file("extdata", "example_article.txt", package = "disclosures")
#' profile <- disclosure_profile(read_fulltext(f), doc_id = "example")
#' t(profile)
disclosure_profile <- function(x, doc_id = NULL, check_links = FALSE, ...) {
  x <- as.character(x)
  ids <- doc_ids(x, doc_id)
  st <- extract_statements(x, doc_id = ids, ...)
  joined <- function(type) {
    vapply(ids, function(d) {
      s <- st$statement[st$doc_id == d & st$type == type]
      if (length(s)) paste(s, collapse = " ") else NA_character_
    }, character(1), USE.NAMES = FALSE)
  }
  out <- data.frame(doc_id = ids, stringsAsFactors = FALSE)
  for (type in statement_types()) out[[paste0("has_", type)]] <- ids %in% st$doc_id[st$type == type]

  das <- joined("data_availability")
  out$data_availability <- classify_data_availability(das)$category

  avail <- paste(ifelse(is.na(das), "", das), ifelse(is.na(joined("code_availability")), "",
                                                     joined("code_availability")))
  avail[!nzchar(trimws(avail))] <- NA_character_
  repos <- detect_repositories(avail, id = ids, check_links = check_links)
  out$repositories <- vapply(ids, function(d) collapse(repos$repository[repos$id == d]), character(1),
                             USE.NAMES = FALSE)
  out$n_repository_links <- vapply(ids, function(d) sum(repos$id == d & repos$type != "name"), integer(1),
                                   USE.NAMES = FALSE)

  fund <- detect_funding(joined("funding"))
  out$funded <- fund$funded
  out$funders <- fund$funders
  out$grant_ids <- fund$grant_ids

  out$competing_interests <- classify_competing_interests(joined("competing_interests"))$category

  credit <- detect_credit_roles(joined("author_contributions"))
  out$n_credit_roles <- credit$n_roles
  out$uses_credit <- credit$uses_credit
  out$rules_version <- rules_version()
  out
}
