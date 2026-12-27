test_that("Character values are always serialized as literals", {
  xsd <- "http://www.w3.org/2001/XMLSchema#"

  values <- c(
    "a", "https://example.org", "<urn:uuid:1234>",
    "_:node1", '"Hello"', ""
  )

  for (value in values) {
    expect_identical(
      rdf_literal(value),
      sprintf('"%s"^^<%sstring>', escape_literal(value), xsd)
    )
  }
})

test_that("R scalar datatypes are correctly inferred", {
  xsd <- "http://www.w3.org/2001/XMLSchema#"

  expect_identical(
    rdf_literal(42L), sprintf('"42"^^<%sinteger>', xsd)
  )
  expect_identical(
    rdf_literal(3.5), sprintf('"3.5"^^<%sdouble>', xsd)
  )
  expect_identical(
    rdf_literal(TRUE), sprintf('"true"^^<%sboolean>', xsd)
  )
  expect_identical(
    rdf_literal(FALSE), sprintf('"false"^^<%sboolean>', xsd)
  )
  expect_identical(
    rdf_literal(as.Date("2026-12-27")),
    sprintf('"2026-12-27"^^<%sdate>', xsd)
  )
  expect_identical(
    rdf_literal(as.POSIXct("2026-12-27 12:00:00", tz = "UTC")),
    rdf_term(as.POSIXct("2026-12-27 12:00:00", tz = "UTC"))
  )
})

test_that("Infinite numeric values use XSD lexical forms", {
  xsd <- "http://www.w3.org/2001/XMLSchema#"

  expect_identical(
    rdf_literal(Inf), sprintf('"INF"^^<%sdouble>', xsd)
  )
  expect_identical(
    rdf_literal(-Inf), sprintf('"-INF"^^<%sdouble>', xsd)
  )
})

test_that("Explicit datatypes override inferred datatypes", {
  datatype <- "http://www.w3.org/2001/XMLSchema#integer"

  expect_identical(
    rdf_literal("0042", datatype = datatype),
    sprintf('"0042"^^<%s>', datatype)
  )
  expect_identical(
    rdf_literal("0042", datatype = iri(datatype)),
    sprintf('"0042"^^<%s>', datatype)
  )
})

test_that("Language-tagged literals are correctly serialized", {
  expect_identical(
    rdf_literal("Lakóház", language = "hu"), '"Lakóház"@hu'
  )
  expect_identical(
    rdf_literal("Colour", language = "en-GB"), '"Colour"@en-GB'
  )
  expect_identical(
    rdf_literal("", language = "en"), '""@en'
  )
})

test_that("Invalid scalar inputs are rejected", {
  expect_error(rdf_literal(NULL), "scalar")
  expect_error(rdf_literal(character()), "scalar")
  expect_error(rdf_literal(c("a", "b")), "scalar")
  expect_error(rdf_literal(list("a")), "scalar")
  expect_error(rdf_literal(NA_character_), "scalar")
  expect_error(rdf_literal(NA_real_), "scalar")
  expect_error(rdf_literal(NaN), "scalar")
  expect_error(rdf_literal(factor("a")), "explicitly convert")
  expect_error(rdf_literal(iri("urn:example:a")), "explicitly convert")
  expect_error(rdf_literal(1 + 2i), "unsupported input")
})

test_that("Invalid literal qualifiers are rejected", {
  expect_error(
    rdf_literal("a", datatype = "urn:example:type", language = "en"),
    "mutually exclusive"
  )

  expect_error(rdf_literal("a", language = "@en"), "language tag")
  expect_error(rdf_literal("a", language = "en_GB"), "language tag")
  expect_error(rdf_literal("a", language = ""), "language tag")
  expect_error(rdf_literal("a", language = NA_character_))
  expect_error(rdf_literal("a", language = c("en", "hu")))
  expect_error(rdf_literal(42L, language = "en"), "character input")

  expect_error(rdf_literal("a", datatype = "relative"))
  expect_error(rdf_literal("a", datatype = NA_character_))
  expect_error(rdf_literal("a", datatype = c("urn:a", "urn:b")))
})

test_that("Constructed literals conform to the shared RDF grammar", {
  pattern <- paste0("\\A", rdf_grammar()$literal_term, "\\z")

  literals <- c(
    rdf_literal("a"),
    rdf_literal("Lakóház", language = "hu"),
    rdf_literal(42L),
    rdf_literal(Inf),
    rdf_literal("Line\nbreak"),
    rdf_literal('A "quotation"')
  )

  expect_true(all(grepl(pattern, literals, perl = TRUE)))
})

test_that("Explicit literals preserve evidentiary lexical identity", {
  values <- c(
    "<urn:uuid:1234>", "https://example.org", "a",
    "_:node1", '"Hello"', "Dēliņi",
    "Line\nbreak", "Back\\slash", ""
  )

  for (value in values) {
    triple <- n_triple(
      s = "<urn:example:assertion>",
      p = "<urn:example:evidence>",
      o = rdf_literal(value)
    )

    parsed <- parse_ntriples(triple, compact = FALSE)

    expect_identical(parsed$o, value)
    expect_identical(parsed$o_type, "literal")
    expect_identical(
      parsed$o_datatype,
      "http://www.w3.org/2001/XMLSchema#string"
    )
  }
})
