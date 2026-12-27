test_that("Named graph statements are serialized correctly", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")
  o <- iri("urn:example:o")

  expect_identical(
    n_quad(s, p, o, iri("urn:example:g")),
    "<urn:example:s> <urn:example:p> <urn:example:o> <urn:example:g> ."
  )

  expect_identical(
    n_quad(s, p, o, blank_node("g1")),
    "<urn:example:s> <urn:example:p> <urn:example:o> _:g1 ."
  )

  expect_identical(
    n_quad(s, p, o, "https://example.org/g"),
    paste(
      n_triple(s, p, o) |> sub(" \\.$", "", x = _),
      "<https://example.org/g> ."
    )
  )
})

test_that("Default graph statements are identical to N-Triples", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")

  expect_identical(n_quad(s, p, "value"), n_triple(s, p, "value"))
  expect_identical(n_quad(s, p, 42L, NULL), n_triple(s, p, 42L))
  expect_identical(n_quad(s, "a", s), n_triple(s, "a", s))
})

test_that("Invalid graph names are rejected", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")

  expect_error(n_quad(s, p, "value", "graph"), "graph must be")
  expect_error(n_quad(s, p, "value", 42L), "graph must be")
  expect_error(n_quad(s, p, "value", rdf_literal("g")), "graph must be")
  expect_error(n_quad(s, p, "value", NA_character_), "non-missing")
  expect_error(n_quad(s, p, "value", character()), "scalar")
})

test_that("Statement position constraints apply to N-Quads", {
  s <- iri("urn:example:s")
  g <- iri("urn:example:g")

  expect_error(n_quad("subject", "a", s, g), "subject must be")
  expect_error(n_quad(s, blank_node("p"), s, g), "predicate must be")
})

test_that("Deduplication preserves graph membership", {
  s <- iri("urn:example:s")
  p <- iri("urn:example:p")

  q1 <- n_quad(s, p, "value", iri("urn:example:g1"))
  q2 <- n_quad(s, p, "value", iri("urn:example:g2"))
  q3 <- n_quad(s, p, "value")

  expect_identical(
    n_quads(c(q1, q2, q1, q3, q2)),
    c(q1, q2, q3)
  )

  expect_identical(n_quads(character()), character())
})
