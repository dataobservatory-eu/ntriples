directory <- "fixtures/rdf11/nquads"

manifest <- readLines(file.path(directory, "manifest.ttl"))

actions <- grep("mf:action\\s+<", manifest, value = TRUE)
filenames <- sub(".*mf:action\\s+<([^>]+)>.*", "\\1", actions)

fixtures <- file.path(directory, filenames)
negative <- grepl("-bad-", filenames, fixed = TRUE)
positive <- !negative

test_that("All official RDF 1.1 N-Quads fixtures are available", {
  expect_true(all(file.exists(fixtures)))
  expect_length(fixtures[positive], 53L)
  expect_length(fixtures[negative], 34L)
})

test_that("Valid RDF 1.1 N-Quads are accepted", {
  nul_fixtures <- c(
    "literal_all_controls.nq",
    "literal_ascii_boundaries.nq"
  )

  for (f in fixtures[positive]) {
    if (basename(f) %in% nul_fixtures) {
      expect_warning(
        expect_error(parse_rdf_statements(f), NA),
        "NUL character preserved"
      )
    } else {
      expect_error(parse_rdf_statements(f), NA, info = basename(f))
    }
  }
})

test_that("Invalid RDF 1.1 N-Quads are rejected", {
  for (f in fixtures[negative]) {
    expect_error(
      parse_rdf_statements(f),
      "Invalid RDF statements",
      info = basename(f)
    )
  }
})
