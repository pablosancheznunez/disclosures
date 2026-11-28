test_that("data availability categories follow the rules", {
  r <- classify_data_availability(c(
    "The data are openly available in Zenodo at https://doi.org/10.5281/zenodo.1234567.",
    "All data are included in the article and its supplementary information files.",
    "The data that support the findings are available from the corresponding author upon reasonable request.",
    "Due to privacy restrictions, data are not publicly available.",
    "Data will not be shared.",
    "Data sharing is not applicable to this article as no new data were created or analyzed.",
    "We thank the participants.",
    NA))
  expect_equal(r$category, c("repository", "supplementary", "upon_request", "restricted",
                             "not_available", "not_applicable", "unclear", NA))
  expect_match(r$evidence[1], "Zenodo")
})

test_that("mixed statements keep all categories and report the most open", {
  r <- classify_data_availability(
    "Raw data are restricted due to GDPR. Aggregated data are deposited in OSF (https://osf.io/abcde).")
  expect_equal(r$category, "repository")
  expect_match(r$all_categories, "restricted")
})

test_that("repositories are detected by URL, DOI and name", {
  r <- detect_repositories(c(
    "Deposited at https://doi.org/10.5281/zenodo.1234567 and https://github.com/a/b.",
    "Data are in Dryad (doi:10.5061/dryad.abc123).",
    "Code is available on GitLab.",
    "Available on request."), id = c("p1", "p2", "p3", "p4"))
  expect_equal(r$repository, c("Zenodo", "GitHub", "Dryad", "GitLab"))
  expect_equal(r$type, c("url", "url", "doi", "name"))
  expect_false("p4" %in% r$id)
})

test_that("funding is coded as funded, not funded or unknown", {
  r <- detect_funding(c(
    "This work was supported by MCIN/AEI/10.13039/501100011033 under grant PID2021-123456OB-I00.",
    "This research received no specific grant from any funding agency.",
    "Supported by NIH grant R01 MH123456 and the Wellcome Trust.",
    "We thank our colleagues.",
    NA))
  expect_identical(r$funded, c(TRUE, FALSE, TRUE, NA, NA))
  expect_match(r$grant_ids[1], "PID2021-123456OB-I00")
  expect_match(r$funders[1], "Agencia Estatal")
  expect_match(r$funders[3], "Wellcome")
})

test_that("competing interests are classified", {
  r <- classify_competing_interests(c(
    "The authors declare no competing interests.",
    "None.",
    "A.B. has received consulting fees from X. The other authors declare no conflicts of interest.",
    "See the journal website.",
    NA))
  expect_equal(r$category, c("none_declared", "none_declared", "declared", "unclear", NA))
})

test_that("CRediT roles are counted", {
  r <- detect_credit_roles(c(
    "A.B.: Conceptualization, Methodology, Writing - original draft. C.D.: Writing – review & editing.",
    "All authors contributed equally.",
    NA))
  expect_equal(r$n_roles, c(4L, 0L, NA))
  expect_identical(r$uses_credit, c(TRUE, FALSE, NA))
})

test_that("the profile has one row per article", {
  f <- system.file("extdata", "example_article.txt", package = "disclosures")
  p <- disclosure_profile(c(read_fulltext(f), "No statements here."), doc_id = c("a", "b"))
  expect_equal(nrow(p), 2)
  expect_true(p$has_funding[1])
  expect_false(p$has_funding[2])
  expect_equal(p$data_availability, c("repository", NA))
  expect_equal(p$repositories[1], "Zenodo; GitHub")
  expect_equal(p$rules_version, rep(rules_version(), 2))
})

test_that("online services answer when reachable", {
  skip_on_cran()
  skip_if_offline("api.ror.org")
  r <- normalize_funders("Wellcome Trust")
  expect_equal(nrow(r), 1)
  expect_match(r$ror_id, "^https://ror.org/")
})
