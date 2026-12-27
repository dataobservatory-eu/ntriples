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

## Serialisation and parsing preserve RDF term identity,
## literal lexical values and graph membership ------------------

test_that("Explicit literal identity survives an RDF round trip", {
  values <- c(
    "a",
    "https://example.org/resource",
    "<urn:uuid:1234>",
    "_:node1",
    "Finnish Heritage Agency | Finna.fi",
    "Árvíztűrő tükörfúrógép",
    "Line 1\nLine 2",
    ""
  )

  statements <- vapply(values, function(x) {
    n_quad(iri("urn:s"), iri("urn:p"), rdf_literal(x), iri("urn:g"))
  }, character(1), USE.NAMES = FALSE)

  out <- parse_rdf_statements(statements, compact = FALSE)

  expect_identical(out$o, values)
  expect_true(all(out$o_type == "literal"))
  expect_true(all(out$g == "urn:g"))
  expect_true(all(out$g_type == "iri"))
})

test_that("Identical triples retain distinct graph memberships", {
  s <- iri("urn:s")
  p <- iri("urn:p")
  o <- iri("urn:o")

  statements <- n_quads(c(
    n_quad(s, p, o),
    n_quad(s, p, o, iri("urn:g1")),
    n_quad(s, p, o, iri("urn:g2")),
    n_quad(s, p, o, blank_node("g3"))
  ))

  out <- parse_rdf_statements(statements, compact = FALSE)

  expect_equal(nrow(out), 4L)
  expect_true(all(out$s == "urn:s"))
  expect_true(all(out$p == "urn:p"))
  expect_true(all(out$o == "urn:o"))
  expect_identical(
    out$g, c(NA_character_, "urn:g1", "urn:g2", "_:g3")
  )
  expect_identical(
    out$g_type, c(NA_character_, "iri", "iri", "blank")
  )
})

test_that("Literal qualifiers survive an RDF round trip", {
  s <- iri("urn:s")
  p <- iri("urn:p")

  statements <- c(
    n_triple(s, p, rdf_literal("Lakóház", language = "hu")),
    n_triple(s, p, rdf_literal("001",
      datatype =
        "http://www.w3.org/2001/XMLSchema#integer"
    ))
  )

  out <- parse_rdf_statements(statements, compact = FALSE)

  expect_identical(out$o, c("Lakóház", "001"))
  expect_identical(out$o_language, c("hu", NA_character_))
  expect_identical(out$o_datatype, c(
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString",
    "http://www.w3.org/2001/XMLSchema#integer"
  ))
})
