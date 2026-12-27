test_that("DOI prefixes are expanded case-insensitively", {
  expect_identical(
    expand_identifier(c("doi:10.5281/zenodo.123456", "DOI:10.1234/ABC")),
    c(
      "https://doi.org/10.5281/zenodo.123456",
      "https://doi.org/10.1234/ABC"
    )
  )
})

test_that("Explicit ARK identifiers are expanded", {
  expect_identical(
    expand_identifier("ark:/12345/abc"),
    "https://n2t.net/ark:/12345/abc"
  )
})

test_that("Wikidata RDF prefixes are expanded correctly", {
  x <- c(
    "wd:Q42", "wd:P31", "wdt:P31", "p:P31",
    "ps:P31", "pq:P580", "pr:P854", "wds:Q42-abc123"
  )

  expected <- paste0(
    "http://www.wikidata.org/",
    c(
      "entity/Q42", "entity/P31", "prop/direct/P31",
      "prop/P31", "prop/statement/P31", "prop/qualifier/P580",
      "prop/reference/P854", "entity/statement/Q42-abc123"
    )
  )

  expect_identical(expand_identifier(x), expected)
})

test_that("Unprefixed and unrecognised identifiers are preserved", {
  x <- c(
    "Q42", "P31", "10.5281/zenodo.123456", "24604287",
    "C:/documents", "Note:important", "urn:uuid:1234",
    "mailto:info@example.org", "https://example.org", "a"
  )

  expect_identical(expand_identifier(x), x)
})

test_that("Malformed identifier shorthands are not expanded", {
  x <- c(
    "doi:example", "doi:10.1234/", "doi:10.1234/a b",
    "ark:/abc/123", "ark:/12345/", "wd:42", "wd:Q0",
    "wdt:Q42", "ps:Q42", "wds:Q42", "wp:P31"
  )

  expect_identical(expand_identifier(x), x)
})

test_that("Missing and empty values are preserved", {
  expect_identical(expand_identifier(NA_character_), NA_character_)
  expect_identical(expand_identifier(""), "")
  expect_identical(expand_identifier(character()), character())
})

test_that("Identifier expansion is idempotent", {
  x <- c(
    "doi:10.1234/example", "ark:/12345/abc",
    "wd:Q42", "wdt:P31", "Q42", NA_character_
  )

  expanded <- expand_identifier(x)

  expect_identical(expand_identifier(expanded), expanded)
})

test_that("Expanded identifiers can be used as RDF resources", {
  x <- expand_identifier("wd:Q42")

  expect_identical(
    rdf_term(iri(x)),
    "<http://www.wikidata.org/entity/Q42>"
  )
})

test_that("Identifier expansion requires character input", {
  expect_error(expand_identifier(42L), "character vector")
  expect_error(expand_identifier(list("wd:Q42")), "character vector")
  expect_error(expand_identifier(NULL), "character vector")
})
