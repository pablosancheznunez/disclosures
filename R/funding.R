#' Funders recognised in funding statements
#'
#' A dictionary of research funders, with the regular expression used to
#' find each one. It is deliberately short and focused on funders frequent
#' in European, Spanish and international research; extend it for other
#' contexts, or use [normalize_funders()] to match names against the
#' Research Organization Registry.
#'
#' @return A data frame: `funder` and `pattern`.
#' @export
#' @examples
#' head(funder_patterns())
funder_patterns <- function() {
  f <- function(funder, pattern) data.frame(funder = funder, pattern = pattern, stringsAsFactors = FALSE)
  rbind(
    f("European Research Council", "\\b(european research council|erc)\\b"),
    f("European Commission", paste0("\\b(european commission|european union|horizon (2020|europe)|h2020|",
                                    "marie (sk\u0142odowska|sklodowska)[- ]curie|msca|fp7|",
                                    "next ?generation ?eu|comisi\\x{f3}n europea|uni\\x{f3}n europea)\\b")),
    f("Agencia Estatal de Investigacion", paste0("\\b(agencia estatal de investigaci(\\x{f3}|o)n|aei|",
                                                 "state research agency)\\b|mcin/aei")),
    f("Ministerio de Ciencia e Innovacion", paste0("\\b(ministerio de ciencia(,| e) innovaci(\\x{f3}|o)n|",
                                                   "mcin|micinn|ministry of science(,| and) innovation)\\b")),
    f("Instituto de Salud Carlos III", "\\b(instituto de salud carlos iii|isciii)\\b"),
    f("FECYT", "\\b(fecyt|fundaci(\\x{f3}|o)n espa(\\x{f1}|n)ola para la ciencia y la tecnolog)"),
    f("Comunidad de Madrid", "\\b(comunidad de madrid|community of madrid)\\b"),
    f("Fundacion BBVA", "\\b(fundaci(\\x{f3}|o)n bbva|bbva foundation)\\b"),
    f("Fundacion la Caixa", "\\b(la caixa)\\b"),
    f("National Institutes of Health", "\\b(national institutes? of health|nih)\\b"),
    f("National Science Foundation", "\\b(national science foundation|nsf)\\b(?! of china)"),
    f("Wellcome", "\\bwellcome( trust)?\\b"),
    f("UK Research and Innovation", paste0("\\b(uk research and innovation|ukri|esrc|epsrc|ahrc|bbsrc|",
                                           "mrc|nerc|stfc|medical research council)\\b")),
    f("Deutsche Forschungsgemeinschaft", "\\b(deutsche forschungsgemeinschaft|dfg|german research foundation)\\b"),
    f("Agence Nationale de la Recherche", "\\b(agence nationale de la recherche|anr)\\b"),
    f("Swiss National Science Foundation", "\\b(swiss national science foundation|snsf|snf)\\b"),
    f("Dutch Research Council", "\\b(dutch research council|nwo)\\b"),
    f("Austrian Science Fund", "\\b(austrian science fund|fwf)\\b"),
    f("National Natural Science Foundation of China", "\\b(national natural science foundation of china|nsfc)\\b"),
    f("Japan Society for the Promotion of Science", "\\b(japan society for the promotion of science|jsps)\\b"),
    f("Bill & Melinda Gates Foundation", "\\b(gates foundation|bill (and|&) melinda gates)\\b"),
    f("Alfred P. Sloan Foundation", "\\bsloan foundation\\b"),
    f("Arnold Ventures", "\\barnold ventures\\b")
  )
}

no_funding_rule <- paste0(
  "((did not|didn't|has not|have not|does not|do not) (receive|obtain|get)[^.]{0,40}(funding|grant|financial ",
  "support|financing)|received no (specific )?(funding|grant|financial support)|no (specific |external |",
  "dedicated )?(funding|grants?|financial support) (was|were|has been|have been) (received|obtained|provided)|",
  "(is|was) not funded|no funding|unfunded|without (any )?(external )?funding|",
  "no (ha |han )?recibido (ninguna )?financiaci\\x{f3}n|sin financiaci\\x{f3}n)")

funded_rule <- paste0(
  "(funded|supported|financed|sponsored|grant|award|financial support|project|programme|program|",
  "fellowship|scholarship|financiad|subvenci\\x{f3}n|ayuda|proyecto|beca|contrato)")

grant_regex <- paste0(
  "(PID20\\d{2}-\\d{5,7}[A-Z]{2}-[A-Z0-9]{2,3}|",                  # AEI Plan Estatal
  "(?:PDC|TED|CNS|RTI|PLEC|PCI|CEX|RYC|FJC|IJC)20\\d{2}-\\d{5,7}(?:-[A-Z0-9]{1,3})*|",
  "\\b(?:grant|award|project|contract|agreement)(?: agreement)?(?: (?:no|nos|number|numbers|id|ref|code))?",
  "\\.?\\s*(?:#|:)?\\s*[A-Z0-9][A-Z0-9/._-]{3,}[0-9][A-Z0-9/._-]*|",
  "\\b(?:R01|R21|U01|P30|K99)[A-Z]{0,2}\\s?[A-Z]{0,2}\\d{5,6})")

#' Detect funding, funders and grant identifiers
#'
#' Codes funding statements: whether funding is declared (`TRUE`), declared
#' absent (`FALSE`, "This research received no specific grant ...") or
#' undetermined (`NA`); which funders from [funder_patterns()] are named;
#' and the grant identifiers quoted (Spanish Plan Estatal codes such as
#' `PID2021-123456OB-I00`, NIH codes and numbers after "grant", "project" or
#' "grant agreement").
#'
#' @param statement Character vector of funding statements.
#' @param funders Funder dictionary, as returned by [funder_patterns()].
#' @return A data frame with one row per statement: `funded`, `funders`
#'   (semicolon-separated), `grant_ids` (semicolon-separated) and `evidence`.
#' @export
#' @examples
#' detect_funding(c(
#'   "This work was supported by MCIN/AEI/10.13039/501100011033 under grant PID2021-123456OB-I00.",
#'   "This research received no specific grant from any funding agency.",
#'   NA))
detect_funding <- function(statement, funders = funder_patterns()) {
  statement <- check_statements(statement)
  rows <- lapply(statement, function(st) {
    if (is.na(st) || !nzchar(trimws(st))) {
      return(data.frame(funded = NA, funders = NA_character_, grant_ids = NA_character_,
                        evidence = NA_character_, stringsAsFactors = FALSE))
    }
    s <- split_sentences(st)
    named <- funders$funder[vapply(funders$pattern, hits, logical(1), x = st)]
    ids <- regmatches(st, gregexpr(grant_regex, st, perl = TRUE, ignore.case = FALSE))[[1]]
    ids <- trim_trailing(trimws(sub(paste0("^(?:grant|award|project|contract|agreement)(?: agreement)?",
                                           "(?: (?:no|nos|number|numbers|id|ref|code))?\\.?\\s*(?:#|:)?\\s*"),
                                    "", ids, perl = TRUE, ignore.case = TRUE)))
    ids <- ids[grepl("[0-9]", ids)]
    no_fund <- hits(no_funding_rule, s)
    if (any(no_fund) && !length(named) && !length(ids)) {
      funded <- FALSE
      evidence <- s[no_fund][1]
    } else if (length(named) || length(ids) || any(hits(funded_rule, s))) {
      funded <- TRUE
      evidence <- first_hit(paste0("(", funded_rule, "|", paste(funders$pattern, collapse = "|"), ")"), s)
    } else {
      funded <- NA
      evidence <- NA_character_
    }
    data.frame(funded = funded, funders = collapse(named), grant_ids = collapse(ids),
               evidence = evidence, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Match funder names against the Research Organization Registry
#'
#' Looks up each name with the affiliation-matching service of the Research
#' Organization Registry (ROR), which is open and needs no key, and returns
#' the best match chosen by ROR. Needs an internet connection.
#'
#' @param names Character vector of funder or organisation names.
#' @param timeout Seconds to wait for each request.
#' @return A data frame with one row per name: `name`, `ror_id`,
#'   `ror_name`, `country`, `score` (ROR matching score, 0 to 1) and
#'   `chosen` (whether ROR considers the match reliable). Names that cannot
#'   be matched or looked up have `NA`.
#' @export
#' @examples
#' \donttest{
#' if (curl_available()) normalize_funders("Agencia Estatal de Investigacion")
#' }
normalize_funders <- function(names, timeout = 20) {
  names <- as.character(names)
  rows <- lapply(names, function(nm) {
    empty <- data.frame(name = nm, ror_id = NA_character_, ror_name = NA_character_,
                        country = NA_character_, score = NA_real_, chosen = NA, stringsAsFactors = FALSE)
    if (is.na(nm) || !nzchar(trimws(nm))) return(empty)
    url <- paste0("https://api.ror.org/v2/organizations?affiliation=", utils::URLencode(nm, reserved = TRUE))
    res <- fetch_json(url, timeout)
    items <- res$items
    if (is.null(items) || !length(items)) return(empty)
    best <- items[[1]]
    for (it in items) if (isTRUE(it$chosen)) { best <- it; break }
    org <- best$organization
    disp <- NA_character_
    for (n in org$names) if ("ror_display" %in% unlist(n$types)) disp <- n$value
    country <- tryCatch(org$locations[[1]]$geonames_details$country_name, error = function(e) NULL)
    data.frame(name = nm, ror_id = org$id %||% NA_character_, ror_name = disp,
               country = country %||% NA_character_, score = as.numeric(best$score %||% NA),
               chosen = isTRUE(best$chosen), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

fetch_json <- function(url, timeout = 20) {
  old <- options(timeout = timeout)
  on.exit(options(old))
  con <- url(url, headers = c(`User-Agent` = paste0("disclosures R package (",
                                                    "https://github.com/pablosancheznunez/disclosures)")))
  txt <- tryCatch(suppressWarnings(readLines(con, warn = FALSE, encoding = "UTF-8")),
                  error = function(e) NULL, finally = try(close(con), silent = TRUE))
  if (is.null(txt)) return(NULL)
  tryCatch(jsonlite::fromJSON(paste(txt, collapse = "\n"), simplifyVector = FALSE),
           error = function(e) NULL)
}

#' Check whether internet resources can be reached
#'
#' Used in examples and tests of functions that query online services.
#'
#' @param url Address to try.
#' @return `TRUE` if the address answers, `FALSE` otherwise.
#' @export
#' @examples
#' \donttest{
#' curl_available()
#' }
curl_available <- function(url = "https://api.ror.org/v2/heartbeat") {
  !is.na(http_status(url, timeout = 5))
}
