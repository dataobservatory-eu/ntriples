# IRI and RDF term recognition -------------------------------------------

test_that("rdf_term() recognizes IRIs and RDF syntax", {
  # Absolute HTTP(S) IRIs
  expect_identical(
    rdf_term("https://example.org/id"),
    "<https://example.org/id>"
  )
  expect_identical(
    rdf_term("http://example.org/id"),
    "<http://example.org/id>"
  )
  expect_identical(
    rdf_term("<https://example.org/id>"),
    "<https://example.org/id>"
  )

  # Explicit IRI objects, including non-HTTP schemes
  expect_identical(
    rdf_term(iri("https://example.org/id")),
    "<https://example.org/id>"
  )
  expect_identical(
    rdf_term(iri("urn:uuid:12345678")),
    "<urn:uuid:12345678>"
  )
  expect_identical(
    rdf_term(iri("doi:10.1234/example")),
    "<doi:10.1234/example>"
  )

  # Blank nodes
  expect_identical(rdf_term("_:agent1"), "_:agent1")

  # RDF type shorthand
  rdf_type <- "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>"
  expect_identical(
    rdf_term("a"),
    '"a"^^<http://www.w3.org/2001/XMLSchema#string>'
  )
})


# Typed scalar values ----------------------------------------------------

test_that("rdf_term() serializes R scalar types", {
  xsd <- "http://www.w3.org/2001/XMLSchema#"

  # Numeric
  expect_identical(rdf_term(42L), paste0('"42"^^<', xsd, "integer>"))
  expect_identical(rdf_term(3.5), paste0('"3.5"^^<', xsd, "double>"))

  # Logical
  expect_identical(rdf_term(TRUE), paste0('"true"^^<', xsd, "boolean>"))
  expect_identical(rdf_term(FALSE), paste0('"false"^^<', xsd, "boolean>"))

  # Date
  expect_identical(
    rdf_term(as.Date("2026-11-11")),
    paste0('"2026-11-11"^^<', xsd, "date>")
  )
})


# Date-time serialization ------------------------------------------------

test_that("rdf_term() delegates POSIXct formatting", {
  xsd <- "^^<http://www.w3.org/2001/XMLSchema#dateTime>"

  # UTC with explicit offset
  utc <- as.POSIXct("2026-11-11 12:30:00", tz = "UTC")
  expect_identical(rdf_term(utc), paste0('"2026-11-11T12:30:00+00:00"', xsd))

  # Local time with daylight saving
  local <- as.POSIXct("2026-07-01 12:30:00", tz = "Europe/Budapest")
  expect_identical(rdf_term(local), paste0('"2026-07-01T12:30:00+02:00"', xsd))

  # Fractional seconds
  fractional <- utc + 0.125
  expect_identical(
    rdf_term(fractional),
    paste0('"2026-11-11T12:30:00.125+00:00"', xsd)
  )
})


# Literal escaping -------------------------------------------------------

test_that("rdf_term() escapes special characters", {
  xsd <- "^^<http://www.w3.org/2001/XMLSchema#string>"

  # Quotation marks
  expect_identical(
    rdf_term('A "quoted" title'),
    paste0('"A \\"quoted\\" title"', xsd)
  )

  # Newlines and tabs
  expect_identical(
    rdf_term("First\nSecond"),
    paste0('"First\\nSecond"', xsd)
  )
  expect_identical(
    rdf_term("A\tB"),
    paste0('"A\\tB"', xsd)
  )

  # Windows paths
  expect_identical(
    rdf_term("C:\\Users\\Documents"),
    paste0('"C:\\\\Users\\\\Documents"', xsd)
  )
})


# Input validation -------------------------------------------------------

test_that("rdf_term() rejects unsupported inputs", {
  # Missing and empty values
  expect_error(rdf_term(NULL), "scalar")
  expect_error(rdf_term(character(0)), "scalar")
  expect_error(rdf_term(NA_character_), "scalar")
  expect_error(rdf_term(NA_integer_), "scalar")

  # Non-scalar values
  expect_error(rdf_term(c("one", "two")), "scalar")
  expect_error(rdf_term(1:3), "scalar")

  # Structured values
  expect_error(rdf_term(list("one")), "scalar")
  expect_error(rdf_term(data.frame(x = 1)), "scalar")

  # Person objects belong to person_triples()
  p <- utils::person(given = "Jane", family = "Smith")
  expect_error(rdf_term(p), "scalar")

  # Unsupported scalar types
  expect_error(
    rdf_term(factor("example")),
    "explicitly convert input to character"
  )

  # Factors require explicit conversion
  x <- factor("medium", levels = c("low", "medium", "high"))

  expect_error(rdf_term(x), "explicitly convert input to character")

  expect_identical(
    rdf_term(as.character(x)),
    '"medium"^^<http://www.w3.org/2001/XMLSchema#string>'
  )

  expect_identical(
    rdf_term(as.integer(x)),
    '"2"^^<http://www.w3.org/2001/XMLSchema#integer>'
  )
})


test_that("Explicit blank nodes are serialized correctly", {
  expect_identical(rdf_term(blank_node("node1")), "_:node1")
  expect_identical(rdf_term(blank_node("123")), "_:123")
  expect_identical(rdf_term(blank_node("árvíz")), "_:árvíz")

  expect_error(
    rdf_literal(blank_node("node1")),
    "explicitly convert"
  )
})

test_that("Explicit literals override automatic IRI recognition", {
  expect_identical(
    rdf_term(rdf_literal("https://example.org")),
    '"https://example.org"^^<http://www.w3.org/2001/XMLSchema#string>'
  )

  expect_identical(
    rdf_term('"https://example.org"'),
    '"https://example.org"'
  )
})

test_that("Infinite values use valid XSD lexical forms", {
  xsd <- "http://www.w3.org/2001/XMLSchema#"

  expect_identical(
    rdf_term(Inf), sprintf('"INF"^^<%sdouble>', xsd)
  )
  expect_identical(
    rdf_term(-Inf), sprintf('"-INF"^^<%sdouble>', xsd)
  )
})

## Test predicate shorthand -------------------------------------

test_that("The rdf:type shorthand is restricted to predicates", {
  s <- iri("urn:example:subject")
  p <- iri("urn:example:predicate")
  rdf_type <- "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>"

  expect_identical(
    n_triple(s, "a", iri("urn:example:Class")),
    paste("<urn:example:subject>", rdf_type, "<urn:example:Class> .")
  )

  parsed <- parse_ntriples(n_triple(s, p, "a"))

  expect_identical(parsed$o, "a")
  expect_identical(parsed$o_type, "literal")

  expect_error(n_triple("a", p, "value"), "subject")
})

## Test IRI recognition --------------------------------------

test_that("Conventional IRI schemes are automatically recognised", {
  x <- c(
    "https://example.org",
    "HTTP://example.org",
    "ftp://example.org/file",
    "mailto:info@example.org",
    "urn:isbn:9780140449136"
  )

  expect_identical(
    rdf_term("urn:uuid:12345678"),
    "<urn:uuid:12345678>"
  )

  expect_identical(
    rdf_term(rdf_literal("urn:uuid:12345678")),
    paste0(
      '"urn:uuid:12345678"^^<',
      "http://www.w3.org/2001/XMLSchema#string>"
    )
  )

  expect_identical(
    vapply(x, rdf_term, character(1), USE.NAMES = FALSE),
    paste0("<", x, ">")
  )
})

test_that("Ambiguous identifiers remain literals", {
  x <- c(
    "a", "Q42", "wd:Q42", "C:/documents",
    "doi:10.1234/example", "https://", "mailto:", "urn:"
  )

  expect_identical(
    vapply(x, rdf_term, character(1), USE.NAMES = FALSE),
    vapply(x, rdf_literal, character(1), USE.NAMES = FALSE)
  )
})

test_that("Explicit literal construction overrides IRI recognition", {
  x <- c(
    "https://example.org", "ftp://example.org/file",
    "mailto:info@example.org", "urn:uuid:1234"
  )

  literals <- vapply(x, rdf_literal, character(1), USE.NAMES = FALSE)

  expect_identical(
    vapply(literals, rdf_term, character(1), USE.NAMES = FALSE),
    literals
  )
})

test_that("Identifier expansion composes with RDF term construction", {
  expect_identical(
    rdf_term(expand_identifier("wd:Q42")),
    "<http://www.wikidata.org/entity/Q42>"
  )

  expect_identical(
    rdf_term(expand_identifier("doi:10.1234/example")),
    "<https://doi.org/10.1234/example>"
  )
})
