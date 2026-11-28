#' disclosures: disclosure statements in research articles
#'
#' * [read_fulltext()]: reads a full text from plain text, HTML, JATS XML,
#'   Word (`.docx`) or PDF;
#' * [extract_statements()]: finds data availability, code availability,
#'   funding, competing interests, AI use, author contributions and ethics
#'   statements;
#' * [classify_data_availability()], [detect_repositories()],
#'   [detect_funding()], [normalize_funders()],
#'   [classify_competing_interests()] and [detect_credit_roles()] code what
#'   each statement says;
#' * [disclosure_profile()]: one row per article, ready for analysis.
#'
#' # Principles
#'
#' Rules are explicit, versioned regular expressions (English and Spanish),
#' listed by [statement_patterns()]. Every classification carries the
#' sentence that supports it in an `evidence` column, so results can be
#' audited and a sample validated by hand. A statement that is not found is
#' `NA`, never "no": the package reports what articles declare, not what
#' authors did. Detailed coding of AI-use statements (tools, purposes,
#' oversight) is left to the AIRes package; here AI-use statements are only
#' located.
#'
#' @keywords internal
"_PACKAGE"

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

#' Version of the extraction and classification rules
#'
#' @return A character string. Report it with results so that analyses can
#'   be reproduced.
#' @export
#' @examples
#' rules_version()
rules_version <- function() "1.0.0"
