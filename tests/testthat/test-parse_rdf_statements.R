## Input validation ----
test_that("RDF parser requires character input", {
  expect_error(
    parse_rdf_statements(42L),
    "`x` must be a character vector"
  )
  expect_error(
    parse_rdf_statements(list("statement")),
    "`x` must be a character vector"
  )
  expect_error(
    parse_rdf_statements(NULL),
    "`x` must be a character vector"
  )
})

test_that("RDF parser rejects missing statements", {
  expect_error(
    parse_rdf_statements(NA_character_),
    "`x` must not contain missing values"
  )
  expect_error(
    parse_rdf_statements(c("<urn:s> <urn:p> <urn:o> .", NA_character_)),
    "`x` must not contain missing values"
  )
})

test_that("RDF parser requires a scalar logical compact argument", {
  for (value in list(NA, NULL, 1L, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      parse_rdf_statements(character(), compact = value),
      "`compact` must be TRUE or FALSE"
    )
  }
})

test_that("Mixed RDF statements preserve graph membership", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")
  g <- iri("urn:example:g")

  statements <- c(
    n_triple(s, p, "value"),
    n_quad(s, p, "value", g),
    n_quad(s, p, 42L, blank_node("graph1"))
  )

  out <- parse_rdf_statements(statements, compact = FALSE)

  expect_identical(out$o, c("value", "value", "42"))
  expect_identical(out$g, c(NA_character_, "urn:example:g", "_:graph1"))
  expect_identical(out$g_type, c(NA_character_, "iri", "blank"))
  expect_identical(
    out$o_datatype,
    paste0(
      "http://www.w3.org/2001/XMLSchema#",
      c("string", "string", "integer")
    )
  )
})

test_that("Compact parsing retains applicable graph coordinates", {
  triple <- '<urn:s> <urn:p> "value" .'
  quad <- '<urn:s> <urn:p> "value" <urn:g> .'

  expect_false("g" %in% names(parse_rdf_statements(triple)))
  expect_false("g_type" %in% names(parse_rdf_statements(triple)))

  out <- parse_rdf_statements(c(triple, quad))

  expect_true(all(c("g", "g_type") %in% names(out)))
  expect_false("o_language" %in% names(out))
})

test_that("Empty input preserves the full schema", {
  out <- parse_rdf_statements(character(), compact = FALSE)

  expect_identical(dim(out), c(0L, 9L))
  expect_identical(
    names(out),
    c(
      "s", "p", "o", "s_type", "o_type",
      "o_datatype", "o_language", "g", "g_type"
    )
  )
  expect_true(all(vapply(out, is.character, logical(1))))
})

test_that("Invalid graph terms and excess coordinates are rejected", {
  expect_error(
    parse_rdf_statements('<urn:s> <urn:p> "value" "graph" .'),
    "Invalid RDF statements"
  )

  expect_error(
    parse_rdf_statements("<urn:s> <urn:p> <urn:o> <urn:g> <urn:x> ."),
    "Invalid RDF statements"
  )
})

test_that("Graph IRI escapes are decoded", {
  out <- parse_rdf_statements(
    "<urn:s> <urn:p> <urn:o> <urn:g\\u0031> ."
  )

  expect_identical(out$g, "urn:g1")
  expect_identical(out$g_type, "iri")
})

test_that("Default graph parsing agrees with the existing parser", {
  statements <- c(
    '<urn:s> <urn:p> "value" .',
    '<urn:s> <urn:p> "Lakóház"@hu .',
    "_:node1 <urn:p> <urn:o> ."
  )

  expect_identical(
    parse_rdf_statements(statements),
    parse_ntriples(statements)
  )
})
