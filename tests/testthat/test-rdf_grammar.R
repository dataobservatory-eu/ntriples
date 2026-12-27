# Match a complete RDF term against a grammar component.
matches_grammar <- function(x, pattern) {
  grepl(paste0("\\A(?:", pattern, ")\\z"), x, perl = TRUE)
}

test_that("RDF grammar provides all required components", {
  grammar <- rdf_grammar()

  expect_type(grammar, "list")
  expect_named(grammar, c(
    "uchar", "echar", "iri", "blank", "literal",
    "language", "literal_term", "resource", "object"
  ))

  expect_true(all(lengths(grammar) == 1L))
  expect_true(all(vapply(grammar, is.character, logical(1))))
})

test_that("Unicode escape sequences are recognised", {
  pattern <- rdf_grammar()$uchar

  expect_true(all(matches_grammar(
    c("\\u0041", "\\U0001F600", "\\u0000"), pattern
  )))

  expect_false(any(matches_grammar(
    c("\\u123", "\\uXYZW", "\\U1234567", "\\x41"), pattern
  )))
})

test_that("Character escape sequences are recognised", {
  pattern <- rdf_grammar()$echar

  expect_true(all(matches_grammar(
    c(
      "\\t", "\\b", "\\n", "\\r", "\\f",
      "\\\"", "\\'", "\\\\"
    ), pattern
  )))

  expect_false(any(matches_grammar(
    c("\\a", "\\v", "\\x", "\\q"), pattern
  )))
})

test_that("Absolute IRIs are recognised", {
  pattern <- rdf_grammar()$iri

  expect_true(all(matches_grammar(
    c(
      "<https://example.org/resource>",
      "<urn:example:resource>",
      "<http://example.org/Dēliņi>",
      "<http://example.org/\\u0041>"
    ), pattern
  )))

  expect_false(any(matches_grammar(
    c(
      "<relative>",
      "<>",
      "<https://example.org/a b>",
      "<https://example.org/a\\q>",
      "https://example.org/resource"
    ), pattern
  )))
})

test_that("Blank node identifiers are recognised", {
  pattern <- rdf_grammar()$blank

  expect_true(all(matches_grammar(
    c("_:a", "_:node1", "_:node-1", "_:node.1", "_:1"),
    pattern
  )))

  expect_false(any(matches_grammar(
    c("_:", "_:node.", "_:node 1", "node1"), pattern
  )))
})

test_that("Quoted lexical values are recognised", {
  pattern <- rdf_grammar()$literal

  expect_true(all(matches_grammar(
    c(
      '""',
      '"Hello World"',
      '"Dēliņi"',
      '"Line\\nbreak"',
      '"Escaped \\"quotation\\""'
    ), pattern
  )))

  expect_false(any(matches_grammar(
    c("Hello", '"unclosed', '"invalid\\q"', '"text"@en'),
    pattern
  )))
})

test_that("Language tags are recognised", {
  pattern <- rdf_grammar()$language

  expect_true(all(matches_grammar(
    c("@en", "@hu", "@en-GB", "@zh-Hant-TW"), pattern
  )))

  expect_false(any(matches_grammar(
    c("@", "@en-", "@123", "@en_GB"), pattern
  )))
})

test_that("Complete RDF literals are recognised", {
  pattern <- rdf_grammar()$literal_term

  expect_true(all(matches_grammar(
    c(
      '"Hello"',
      '"Hello"@en',
      '"Lakóház"@hu',
      '"42"^^<http://www.w3.org/2001/XMLSchema#integer>'
    ), pattern
  )))

  expect_false(any(matches_grammar(
    c('"Hello"@', '"42"^^<integer>', '"Hello"@en@hu'),
    pattern
  )))
})

test_that("Resources exclude literals", {
  pattern <- rdf_grammar()$resource

  expect_true(all(matches_grammar(
    c("<urn:example:resource>", "_:node1"), pattern
  )))

  expect_false(any(matches_grammar(
    c('"Hello"', '"Hello"@en', '"42"'), pattern
  )))
})

test_that("Objects accept all RDF 1.1 term categories", {
  pattern <- rdf_grammar()$object

  expect_true(all(matches_grammar(
    c(
      "<urn:example:resource>",
      "_:node1",
      '"Hello"',
      '"Hello"@en',
      '"42"^^<http://www.w3.org/2001/XMLSchema#integer>'
    ), pattern
  )))

  expect_false(any(matches_grammar(
    c("42", "Hello", "<relative>", "_:"), pattern
  )))
})
