# disclosures

<!-- badges: start -->
<!-- badges: end -->

**disclosures** locates and codes the statements that research articles
carry outside the main text:

| Statement | Located by | Coded by |
|---|---|---|
| Data availability | `extract_statements()` | `classify_data_availability()`, `detect_repositories()` |
| Code availability | `extract_statements()` | `detect_repositories()` |
| Funding | `extract_statements()` | `detect_funding()`, `normalize_funders()` (ROR) |
| Competing interests | `extract_statements()` | `classify_competing_interests()` |
| Author contributions | `extract_statements()` | `detect_credit_roles()` (CRediT) |
| AI use | `extract_statements()` | see the AIRes package |
| Ethics | `extract_statements()` | — |

`disclosure_profile()` puts everything together, one row per article.

## Principles

* **Explicit rules.** Regular expressions in English and Spanish, listed by
  `statement_patterns()`, `repository_patterns()` and `funder_patterns()`,
  and versioned (`rules_version()`).
* **Evidence.** Every classification carries the sentence that supports it.
* **Declared, not inferred.** A statement that is not found is `NA`, never
  "no".

## Installation

``` r
# install.packages("remotes")
remotes::install_github("pablosancheznunez/disclosures")
```

## Example

``` r
library(disclosures)

f <- system.file("extdata", "example_article.txt", package = "disclosures")
txt <- read_fulltext(f)          # also .html, .xml (JATS), .docx, .pdf

extract_statements(txt)
disclosure_profile(txt, doc_id = "example")

classify_data_availability(
  "The data are available from the corresponding author upon reasonable request."
)
```

## Licence

MIT © Pablo Sánchez-Núñez
