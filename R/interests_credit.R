coi_none_rule <- paste0(
  "(no (known |potential |relevant |financial )*(competing|conflicts?|conflicting) (of )?interests?|",
  "(declare|declares|report|reports|have|has) (that (they|he|she) (have|has) )?no ",
  "(known |potential |relevant |financial )*(competing|conflicts?|conflicting)|",
  "nothing to (declare|disclose)|no (relevant )?(financial )?(relationships|disclosures)|",
  "there (is|are) no (competing|conflicts?)|none declared|^none\\.?$|",
  "(no|ning\\x{fa}n) (existe|hay|tiene[n]?)? ?conflictos? de inter(\\x{e9}s|eses)|",
  "declaran? no tener (ning\\x{fa}n )?conflicto|sin conflictos? de inter(\\x{e9}s|eses))")

coi_declared_rule <- paste0(
  "(received|receives|receiving|reports? (grants?|fees|personal fees)|(personal|consulting|speaker|",
  "advisory|lecture) fees|honorari|consult(ant|ancy|ing|s for)|employ(ee|ed|ment)|shareholder|",
  "(holds?|owns?) (shares|stock|equity)|stock options|advisory board|board member|patents?|",
  "royalt|founder|co-founder|editor (of|for|at|in)|editorial board|is a member of|recib|honorarios|",
  "consultor|empleado|acciones de)")

#' Classify competing interest statements
#'
#' Codes whether a competing (conflict of) interest statement declares no
#' interests (`none_declared`) or declares at least one (`declared`).
#' Statements that mention both ("X received fees from Y; the other authors
#' declare no competing interests") are `declared`. Statements that match
#' neither rule are `unclear`.
#'
#' @param statement Character vector of competing interest statements.
#' @return A data frame with one row per statement: `category` and
#'   `evidence`.
#' @export
#' @examples
#' classify_competing_interests(c(
#'   "The authors declare no competing interests.",
#'   "A.B. has received fees from Company X. The other authors declare no conflicts.",
#'   NA))
classify_competing_interests <- function(statement) {
  statement <- check_statements(statement)
  rows <- lapply(statement, function(st) {
    if (is.na(st) || !nzchar(trimws(st))) {
      return(data.frame(category = NA_character_, evidence = NA_character_, stringsAsFactors = FALSE))
    }
    s <- split_sentences(st)
    none <- hits(coi_none_rule, s)
    declared <- hits(coi_declared_rule, s) & !none
    if (any(declared)) {
      data.frame(category = "declared", evidence = s[declared][1], stringsAsFactors = FALSE)
    } else if (any(none)) {
      data.frame(category = "none_declared", evidence = s[none][1], stringsAsFactors = FALSE)
    } else {
      data.frame(category = "unclear", evidence = s[1], stringsAsFactors = FALSE)
    }
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

credit_roles <- c(
  "Conceptualization" = "conceptuali[sz]ation|conceptualizaci\\x{f3}n",
  "Data curation" = "data curation|curaci\\x{f3}n de (los )?datos",
  "Formal analysis" = "formal analysis|an\\x{e1}lisis formal",
  "Funding acquisition" = "funding acquisition|(obtenci\\x{f3}n|adquisici\\x{f3}n) de (la )?financiaci\\x{f3}n",
  "Investigation" = "\\binvestigation\\b|\\binvestigaci\\x{f3}n\\b",
  "Methodology" = "methodology|metodolog\\x{ed}a",
  "Project administration" = "project administration|administraci\\x{f3}n del proyecto",
  "Resources" = "\\bresources\\b|\\brecursos\\b",
  "Software" = "\\bsoftware\\b",
  "Supervision" = "supervision|supervisi\\x{f3}n",
  "Validation" = "validation|validaci\\x{f3}n",
  "Visualization" = "visuali[sz]ation|visualizaci\\x{f3}n",
  "Writing - original draft" = paste0("writing\\s*[-\u2013\u2014:,]?\\s*(the )?original draft|",
                                      "original draft (preparation|writing)|redacci\\x{f3}n\\s*[-\u2013:,]?",
                                      "\\s*(del )?borrador original"),
  "Writing - review & editing" = paste0("writing\\s*[-\u2013\u2014:,]?\\s*review (&|and) editing|",
                                        "review (&|and) editing|redacci\\x{f3}n\\s*[-\u2013:,]?\\s*",
                                        "revisi\\x{f3}n y edici\\x{f3}n")
)

#' Detect CRediT roles in author contribution statements
#'
#' Counts which of the 14 roles of the Contributor Roles Taxonomy (CRediT,
#' ANSI/NISO Z39.104-2022) an author contribution statement names, in
#' English or Spanish. A statement naming three or more roles is taken to
#' use the taxonomy (`uses_credit`).
#'
#' @param statement Character vector of author contribution statements.
#' @return A data frame with one row per statement: `n_roles`, `roles`
#'   (semicolon-separated) and `uses_credit`.
#' @export
#' @examples
#' detect_credit_roles(paste(
#'   "A.B.: Conceptualization, Methodology, Writing - original draft.",
#'   "C.D.: Formal analysis, Software, Writing - review & editing."))
detect_credit_roles <- function(statement) {
  statement <- check_statements(statement)
  rows <- lapply(statement, function(st) {
    if (is.na(st) || !nzchar(trimws(st))) {
      return(data.frame(n_roles = NA_integer_, roles = NA_character_, uses_credit = NA,
                        stringsAsFactors = FALSE))
    }
    found <- names(credit_roles)[vapply(credit_roles, hits, logical(1), x = st)]
    data.frame(n_roles = length(found), roles = collapse(found), uses_credit = length(found) >= 3L,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
