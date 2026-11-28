das_rules <- c(
  not_applicable = paste0(
    "(not applicable|\\bn/?a\\b\\.?$|no (new )?(data|datasets?) (were|was|have been|has been) ",
    "(generated|created|collected|produced|analy[sz]ed|used)|data sharing (is )?not applicable|",
    "no data (are|is) associated|does not (contain|include|use) (any )?(data|datasets)|",
    "no aplica|no se (han )?(generado|analizado) datos)"),
  repository = paste0(
    "(deposited (in|at|on|into)|archived (in|at|on)|(openly|publicly|freely) (available|accessible) ",
    "(in|at|on|from|via|through)|available (in|at|on|from|via) (the )?(zenodo|osf|open science framework|",
    "figshare|dryad|github|gitlab|dataverse|mendeley data|icpsr|kaggle|hugging ?face|pangaea|genbank|",
    "gene expression omnibus|geo|arrayexpress|pride|ena|repository|repositories|archive)|",
    "accession (numbers?|codes?|ids?)|https?://|\\bdoi:|10\\.\\d{4,9}/|",
    "est\\x{e1}n disponibles en|depositad[oa]s en|repositorio)"),
  supplementary = paste0(
    "(supplementary (material|materials|information|data|files?|tables?|datasets?)|",
    "supporting information|(within|in) the (article|paper|manuscript)( and its supplementary)?|",
    "included in (this|the) (published )?(article|paper)|appendix|material suplementario|",
    "informaci\\x{f3}n complementaria)"),
  upon_request = paste0(
    "((upon|on) (reasonable |justified |formal )?request|(from|by contacting|by request to) the ",
    "(corresponding |first |senior )?authors?|contact(ing)? the (corresponding )?authors?|",
    "available (by|through) request|(previa|bajo) (solicitud|petici\\x{f3}n)|",
    "solicit\\w* (al|a los) autor)"),
  restricted = paste0(
    "(restrictions apply|not (publicly|openly|freely) available|(are|is) (confidential|proprietary)|",
    "privacy|ethical (reasons|restrictions|concerns)|data protection|gdpr|third[- ]party|",
    "under licen[cs]e|cannot be (shared|made (publicly )?available)|sensitive|restricted access|",
    "controlled access|confidencial|protecci\\x{f3}n de datos)"),
  not_available = paste0(
    "((data|they) (are|is|will) not (be )?(available|shared|made available)|will not be (shared|released)|",
    "no (data|datasets?) (are|is|will be) (available|shared)|not available|no est\\x{e1}n disponibles)")
)

openness_order <- c("not_applicable", "repository", "supplementary", "upon_request", "restricted",
                    "not_available")

#' Classify data availability statements
#'
#' Codes what a data availability statement says about access to the data,
#' using explicit rules (see Details). Several categories can apply at once
#' ("raw data are restricted; aggregated data are in Zenodo"): all are kept
#' in `all_categories`, and `category` is the most open of them.
#'
#' Categories, from most to least open: `repository` (deposited in a
#' repository, or a link, DOI or accession number is given), `supplementary`
#' (in the article or its supplementary material), `upon_request` (from the
#' authors on request), `restricted` (access limited by privacy, ethics,
#' licences or third parties), `not_available` (data will not be shared).
#' `not_applicable` is used when no data were generated or analysed and takes
#' precedence. A statement that matches no rule is `unclear`; a missing
#' statement is `NA`.
#'
#' @param statement Character vector of data availability statements, for
#'   example the `statement` column of [extract_statements()].
#' @return A data frame with one row per statement: `category`,
#'   `all_categories` (semicolon-separated) and `evidence` (the sentence that
#'   supports `category`).
#' @export
#' @examples
#' classify_data_availability(c(
#'   "The data are openly available in Zenodo at https://doi.org/10.5281/zenodo.1234567.",
#'   "The data that support the findings are available from the corresponding author upon request.",
#'   "Data sharing is not applicable as no new data were created.",
#'   NA))
classify_data_availability <- function(statement) {
  statement <- check_statements(statement)
  rows <- lapply(statement, function(st) {
    if (is.na(st) || !nzchar(trimws(st))) {
      return(data.frame(category = NA_character_, all_categories = NA_character_,
                        evidence = NA_character_, stringsAsFactors = FALSE))
    }
    s <- split_sentences(st)
    matched <- vapply(openness_order, function(cat) any(hits(das_rules[[cat]], s)), logical(1))
    # "not publicly available" must not count as open availability.
    if (matched[["restricted"]] && matched[["repository"]] &&
        !any(hits(paste0("(https?://|10\\.\\d{4,9}/|deposited|archived|accession|zenodo|osf|figshare|",
                         "dryad|github|dataverse|repositor)"), s))) {
      matched[["repository"]] <- FALSE
    }
    if (matched[["not_available"]] && (matched[["restricted"]] || matched[["upon_request"]])) {
      matched[["not_available"]] <- FALSE
    }
    cats <- openness_order[matched]
    if (!length(cats)) {
      return(data.frame(category = "unclear", all_categories = "unclear", evidence = s[1],
                        stringsAsFactors = FALSE))
    }
    data.frame(category = cats[1], all_categories = paste(cats, collapse = "; "),
               evidence = first_hit(das_rules[[cats[1]]], s), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
