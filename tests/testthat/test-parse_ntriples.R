# RDF 1.1 conformance fixtures --------------------------------------

fixtures <- list.files(
  testthat::test_path("fixtures", "rdf11"),
  pattern = "\\.nt$",
  full.names = TRUE
)

negative <- grepl("-bad-", basename(fixtures))
nul <- basename(fixtures) == "literal_ascii_boundaries.nt"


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
      "Invalid N-Triples",
      info = basename(f)
    )
  }
})

# Embedded NUL representation --------------------------------------

test_that("Embedded NUL characters are preserved with a warning", {
  expect_warning(
    result <- parse_ntriples(fixtures[nul]),
    "Embedded NUL"
  )

  expect_equal(nrow(result), 1L)
  expect_true(grepl("\\u0000", result$o, fixed = TRUE))
})
