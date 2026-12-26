# RDF 1.1 conformance fixtures --------------------------------------

fixtures <- list.files(
  testthat::test_path("fixtures", "rdf11"),
  pattern = "\\.nt$",
  full.names = TRUE
)

negative <- grepl("-bad-", basename(fixtures))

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
      "Invalid N-Triples",
      info = basename(f)
    )
  }
})

# Embedded NUL representation --------------------------------------

test_that("NUL characters are preserved with a warning", {
  for (f in fixtures[nul]) {
    expect_warning(
      result <- parse_ntriples(f),
      "NUL character preserved"
    )

    expect_equal(nrow(result), 1L)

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
