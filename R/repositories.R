#' Data and code repositories recognised
#'
#' The repositories that [detect_repositories()] recognises, with the
#' patterns used for their web addresses, their DOI prefixes and their names
#' when cited without a link. Pass an extended copy to
#' `detect_repositories()` to recognise more.
#'
#' @return A data frame: `repository`, `domain` (regular expression matched
#'   against URLs), `doi_prefix` (or `NA`) and `name` (regular expression for
#'   mentions without a link).
#' @export
#' @examples
#' repository_patterns()$repository
repository_patterns <- function() {
  r <- function(repository, domain, doi_prefix, name) {
    data.frame(repository = repository, domain = domain, doi_prefix = doi_prefix, name = name,
               stringsAsFactors = FALSE)
  }
  rbind(
    r("Zenodo", "zenodo\\.org", "10.5281", "\\bzenodo\\b"),
    r("OSF", "osf\\.io", "10.17605", "\\b(osf|open science framework)\\b"),
    r("Figshare", "figshare\\.com", "10.6084", "\\bfigshare\\b"),
    r("Dryad", "datadryad\\.org", "10.5061", "\\bdryad\\b"),
    r("Harvard Dataverse", "dataverse\\.harvard\\.edu", "10.7910", "\\bharvard dataverse\\b"),
    r("Dataverse", "dataverse", NA, "\\bdataverse\\b"),
    r("Mendeley Data", "data\\.mendeley\\.com", "10.17632", "\\bmendeley data\\b"),
    r("ICPSR", "icpsr\\.umich\\.edu", "10.3886", "\\b(open)?icpsr\\b"),
    r("Code Ocean", "codeocean\\.com", "10.24433", "\\bcode ocean\\b"),
    r("PANGAEA", "pangaea\\.de", "10.1594", "\\bpangaea\\b"),
    r("UK Data Service", "ukdataservice\\.ac\\.uk", "10.5255", "\\buk data service\\b"),
    r("GitHub", "github\\.com|github\\.io", NA, "\\bgithub\\b"),
    r("GitLab", "gitlab\\.", NA, "\\bgitlab\\b"),
    r("Bitbucket", "bitbucket\\.org", NA, "\\bbitbucket\\b"),
    r("Software Heritage", "softwareheritage\\.org", NA, "\\bsoftware heritage\\b"),
    r("Kaggle", "kaggle\\.com", NA, "\\bkaggle\\b"),
    r("Hugging Face", "huggingface\\.co", NA, "\\bhugging ?face\\b"),
    r("GenBank / NCBI", "ncbi\\.nlm\\.nih\\.gov", NA, "\\b(genbank|ncbi|sequence read archive|sra)\\b"),
    r("GEO", "ncbi\\.nlm\\.nih\\.gov/geo", NA, "\\b(gene expression omnibus)\\b"),
    r("EMBL-EBI", "ebi\\.ac\\.uk", NA, "\\b(arrayexpress|embl-ebi|european nucleotide archive|pride)\\b"),
    r("Protein Data Bank", "rcsb\\.org|wwpdb\\.org", NA, "\\bprotein data bank\\b"),
    r("CRAN", "cran\\.r-project\\.org", NA, "\\bcran\\b"),
    r("PyPI", "pypi\\.org", NA, "\\bpypi\\b"),
    r("e-cienciaDatos", "edatos\\.consorciomadrono\\.es", "10.21950", "\\be-?cienciadatos\\b")
  )
}

url_regex <- "https?://[^\\s<>\"'()\\[\\]{}]+"
doi_regex <- "\\b10\\.\\d{4,9}/[^\\s<>\"'\\[\\]{}]+"

trim_trailing <- function(x) sub("[].,;:)]+$", "", x)

#' Detect the repositories cited in statements
#'
#' Extracts web addresses and DOIs from statements and names the
#' repository each one points to (by domain or DOI prefix); repositories
#' named without a link ("deposited in Zenodo") are reported too.
#' Optionally checks that each web address resolves.
#'
#' @param statement Character vector of statements, typically data or code
#'   availability statements.
#' @param id Optional identifiers, one per statement, carried to the result.
#' @param repositories Repository rules, as returned by
#'   [repository_patterns()].
#' @param check_links If `TRUE`, sends a request to each address and records
#'   the HTTP status. Needs an internet connection.
#' @param timeout Seconds to wait for each address when `check_links = TRUE`.
#' @return A data frame with one row per repository reference: `id`,
#'   `repository` (`NA` if a link points to an unrecognised site), `type`
#'   (`url`, `doi` or `name`), `identifier` and, when `check_links = TRUE`,
#'   `http_status` and `resolves` (`NA` when the server answers but refuses
#'   automated requests, with status 403, 405 or 429).
#' @export
#' @examples
#' detect_repositories(c(
#'   "Data are deposited in Zenodo (https://doi.org/10.5281/zenodo.1234567).",
#'   "Code is available on GitHub.",
#'   "Data are available on request."))
detect_repositories <- function(statement, id = NULL, repositories = repository_patterns(),
                                check_links = FALSE, timeout = 10) {
  statement <- check_statements(statement)
  id <- id %||% as.character(seq_along(statement))
  if (length(id) != length(statement)) stop("`id` must have the same length as `statement`.", call. = FALSE)
  rows <- list()
  for (i in seq_along(statement)) {
    st <- statement[i]
    if (is.na(st)) next
    urls <- trim_trailing(regmatches(st, gregexpr(url_regex, st, perl = TRUE))[[1]])
    rest <- st
    for (u in urls) rest <- sub(u, " ", rest, fixed = TRUE)
    dois <- trim_trailing(regmatches(rest, gregexpr(doi_regex, rest, perl = TRUE))[[1]])
    found <- character(0)
    for (u in unique(urls)) {
      repo <- repo_for_url(u, repositories)
      rows[[length(rows) + 1L]] <- data.frame(id = id[i], repository = repo, type = "url",
                                              identifier = u, stringsAsFactors = FALSE)
      found <- c(found, repo)
    }
    for (d in unique(dois)) {
      repo <- repo_for_doi(d, repositories)
      rows[[length(rows) + 1L]] <- data.frame(id = id[i], repository = repo, type = "doi",
                                              identifier = d, stringsAsFactors = FALSE)
      found <- c(found, repo)
    }
    for (k in seq_len(nrow(repositories))) {
      repo <- repositories$repository[k]
      if (repo %in% found) next
      if (hits(repositories$name[k], rest)) {
        # "Dataverse" is reported once even if "Harvard Dataverse" matched.
        if (repo == "Dataverse" && "Harvard Dataverse" %in% found) next
        rows[[length(rows) + 1L]] <- data.frame(id = id[i], repository = repo, type = "name",
                                                identifier = NA_character_, stringsAsFactors = FALSE)
        found <- c(found, repo)
      }
    }
  }
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(id = character(0), repository = character(0), type = character(0),
               identifier = character(0), stringsAsFactors = FALSE)
  if (check_links) {
    targets <- ifelse(out$type == "doi", paste0("https://doi.org/", out$identifier), out$identifier)
    status <- vapply(targets, http_status, integer(1), timeout = timeout, USE.NAMES = FALSE)
    out$http_status <- status
    out$resolves <- ifelse(is.na(status), FALSE, ifelse(status < 400L, TRUE,
                           ifelse(status %in% c(403L, 405L, 429L), NA, FALSE)))
  }
  rownames(out) <- NULL
  out
}

repo_for_url <- function(u, repositories) {
  doi_in_url <- regmatches(u, regexpr("10\\.\\d{4,9}/", u))
  if (length(doi_in_url)) {
    repo <- repo_for_doi(sub("/$", "", doi_in_url), repositories)
    if (!is.na(repo)) return(repo)
  }
  host_path <- sub("^https?://", "", tolower(u))
  # More specific domains (GEO under NCBI) are listed after general ones.
  matched <- repositories$repository[vapply(repositories$domain, function(d) grepl(d, host_path, perl = TRUE),
                                            logical(1))]
  if (length(matched)) matched[length(matched)] else NA_character_
}

repo_for_doi <- function(d, repositories) {
  prefix <- sub("/.*$", "", d)
  repo <- repositories$repository[!is.na(repositories$doi_prefix) & repositories$doi_prefix == prefix]
  if (length(repo)) repo[1] else NA_character_
}

http_status <- function(url, timeout = 10) {
  h <- tryCatch(curlGetHeaders(url, redirect = TRUE, verify = TRUE, timeout = timeout),
                error = function(e) NULL)
  if (is.null(h)) return(NA_integer_)
  as.integer(attr(h, "status"))
}
