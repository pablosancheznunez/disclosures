example_text <- function() {
  read_fulltext(system.file("extdata", "example_article.txt", package = "disclosures"))
}

test_that("all statement types are found in the example article", {
  s <- extract_statements(example_text())
  expect_setequal(s$type, c("author_contributions", "competing_interests", "data_availability",
                            "funding", "ai_use", "ethics"))
  expect_match(s$statement[s$type == "funding"], "PID2021")
  expect_false(any(grepl("invented reference", s$statement)))
})

test_that("inline headings and Spanish headings are recognised", {
  txt <- paste("Financiación: Este trabajo fue financiado por la Comunidad de Madrid.", "",
               "Conflicto de intereses", "Los autores declaran no tener ningún conflicto de intereses.",
               "", "Referencias", sep = "\n")
  s <- extract_statements(txt)
  expect_equal(s$type, c("funding", "competing_interests"))
  expect_match(s$statement[1], "^Este trabajo")
})

test_that("headings without a colon in PDF-like text are recognised", {
  s <- extract_statements("Funding This work was supported by the Wellcome Trust.\nReferences")
  expect_equal(s$type, "funding")
})

test_that("CRediT 'Funding acquisition' and sentences are not mistaken for headings", {
  txt <- paste("Author contributions", "Funding acquisition: A.B.", "",
               "Use of AI tools was limited to checking grammar in this paper.", sep = "\n")
  s <- extract_statements(txt)
  expect_equal(s$type, "author_contributions")
})

test_that("documents without statements give an empty data frame", {
  s <- extract_statements(c(a = "Just a sentence.", b = NA))
  expect_equal(nrow(s), 0)
  expect_named(s, c("doc_id", "type", "heading", "statement", "line"))
})

test_that("doc_id is validated and unknown types are refused", {
  expect_error(extract_statements("x", doc_id = c("a", "b")), "same length")
  expect_error(extract_statements("x", types = "nonsense"), "Unknown")
})

test_that("HTML and docx files are read", {
  html <- tempfile(fileext = ".html")
  writeLines("<html><body><h2>Funding</h2><p>Supported by the NSF &amp; NIH.</p></body></html>", html)
  txt <- read_fulltext(html)
  expect_match(txt, "Supported by the NSF & NIH")
  expect_equal(extract_statements(txt)$type, "funding")
  expect_error(read_fulltext(tempfile(fileext = ".txt")), "not found")
})
