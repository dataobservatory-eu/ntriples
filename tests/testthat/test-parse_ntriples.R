# RDF 1.1 conformance fixtures --------------------------------------

fixtures <- list.files(
  testthat::test_path("fixtures", "rdf11"),
  pattern = "\\.nt$",
  full.names = TRUE
)

negative <- grepl("-bad-", basename(fixtures), fixed = TRUE)

nul <- basename(fixtures) %in% c(
  "literal_ascii_boundaries.nt",
  "literal_all_controls.nt"
)

stopifnot(sum(nul) == 2L)

# Positive syntax tests --------------------------------------------

test_that("Valid RDF 1.1 N-Triples are accepted", {
  for (f in fixtures[!negative & !nul]) {
    expect_no_error(parse_ntriples(f))
  }
})

# Negative syntax tests --------------------------------------------

test_that("Invalid RDF 1.1 N-Triples are rejected", {
  for (f in fixtures[negative]) {
    expect_error(
      parse_ntriples(f),
      "Invalid RDF statements",
      info = basename(f)
    )
  }
})

test_that("N-Triples parser rejects named graph statements", {
  expect_error(
    parse_ntriples("<urn:s> <urn:p> <urn:o> <urn:g> ."),
    "Invalid N-Triples: named graphs are not permitted"
  )
})

# Embedded NUL representation --------------------------------------

test_that("NUL characters are preserved with a warning", {
  for (f in fixtures[nul]) {
    expect_warning(
      result <- parse_ntriples(f),
      "NUL character preserved"
    )

    expect_identical(nrow(result), 1L)

    expect_true(
      any(grepl("\\u0000", result$o, fixed = TRUE))
    )
  }
})

# Input validation -------------------------------------------------

test_that("Invalid input produces informative errors", {
  expect_error(
    parse_ntriples(123),
    "`x` must be a character vector",
    fixed = TRUE
  )

  expect_error(
    parse_ntriples(NA_character_),
    "`x` must not contain missing values.",
    fixed = TRUE
  )

  expect_error(
    parse_ntriples(c("", NA_character_)),
    "`x` must not contain missing values.",
    fixed = TRUE
  )
})

test_that("Invalid compact arguments produce informative errors", {
  for (value in list(NA, NULL, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      parse_ntriples(character(), compact = value),
      "`compact` must be TRUE or FALSE.",
      fixed = TRUE
    )
  }
})

# RDF term representation ------------------------------------------

test_that("IRIs and blank nodes are represented correctly", {
  result <- parse_ntriples(c(
    "<urn:s> <urn:p> <urn:o> .",
    "_:b1 <urn:p> _:b2 ."
  ), compact = FALSE)

  expect_identical(result$s, c("urn:s", "_:b1"))
  expect_identical(result$p, rep("urn:p", 2))
  expect_identical(result$o, c("urn:o", "_:b2"))
  expect_identical(result$s_type, c("iri", "blank"))
  expect_identical(result$o_type, c("iri", "blank"))
  expect_true(all(is.na(result$o_datatype)))
  expect_true(all(is.na(result$o_language)))
})

test_that("Literal values and qualifiers are preserved", {
  result <- parse_ntriples(c(
    '<urn:s> <urn:p> "Hello" .',
    '<urn:s> <urn:p> "Bonjour"@fr .',
    paste0(
      '<urn:s> <urn:p> "01"^^',
      "<http://www.w3.org/2001/XMLSchema#integer> ."
    )
  ), compact = FALSE)

  expect_identical(result$o, c("Hello", "Bonjour", "01"))
  expect_identical(result$o_type, rep("literal", 3))

  expect_identical(result$o_datatype, c(
    "http://www.w3.org/2001/XMLSchema#string",
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString",
    "http://www.w3.org/2001/XMLSchema#integer"
  ))

  expect_identical(
    result$o_language,
    c(NA_character_, "fr", NA_character_)
  )
})

test_that("RDF escape sequences are decoded during parsing", {
  result <- parse_ntriples(
    '<urn:\\u0041> <urn:p> "Hello\\nworld" .'
  )

  expect_identical(result$s, "urn:A")
  expect_identical(result$o, "Hello\nworld")
})

# Tabular structure ------------------------------------------------

test_that("Full representation retains all seven columns", {
  result <- parse_ntriples(
    "<urn:s> <urn:p> <urn:o> .",
    compact = FALSE
  )

  expect_named(result, c(
    "s", "p", "o", "s_type", "o_type",
    "o_datatype", "o_language"
  ))

  expect_true(all(vapply(result, is.character, logical(1))))
})

test_that("Compact representation omits unused qualifiers", {
  result <- parse_ntriples("<urn:s> <urn:p> <urn:o> .")

  expect_named(result, c(
    "s", "p", "o", "s_type", "o_type"
  ))

  result <- parse_ntriples('<urn:s> <urn:p> "Hello" .')

  expect_named(result, c(
    "s", "p", "o", "s_type", "o_type", "o_datatype"
  ))

  result <- parse_ntriples('<urn:s> <urn:p> "Hello"@en .')

  expect_identical(ncol(result), 7L)
})

test_that("Empty input returns an empty data frame", {
  for (x in list(character(), "", "# Comment")) {
    result <- parse_ntriples(x, compact = FALSE)

    expect_s3_class(result, "data.frame")
    expect_identical(dim(result), c(0L, 7L))
  }
})
