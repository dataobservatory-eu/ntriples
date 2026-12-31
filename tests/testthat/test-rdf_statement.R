test_that("rdf_statement() assembles default and named graph statements", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")
  o <- blank_node("o")
  g <- iri("urn:example:g")

  expect_identical(
    rdf_statement(s, p, o, caller = "test"),
    "<urn:example:s> <urn:example:p> _:o ."
  )

  expect_identical(
    rdf_statement(s, p, o, g, caller = "test"),
    "<urn:example:s> <urn:example:p> _:o <urn:example:g> ."
  )
})

test_that("rdf_statement() preserves caller-specific error messages", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")

  expect_error(
    rdf_statement("invalid", p, s, caller = "test"),
    "test(): subject must be an IRI or blank node.",
    fixed = TRUE
  )

  expect_error(
    rdf_statement(s, p, s, "invalid", caller = "test"),
    "test(): graph must be an IRI or blank node.",
    fixed = TRUE
  )
})

test_that("Malformed RDF object terms are rejected", {
  invalid <- structure("invalid IRI", class = c("iri", "character"))

  expect_error(
    n_triple(iri("urn:s"), iri("urn:p"), invalid),
    "n_triple(): object must be a valid RDF term.",
    fixed = TRUE
  )
})
