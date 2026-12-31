devtools::load_all()

# RDF 1.2 syntax fixtures ------------------------------------------

files <- list.files(
  "tests/testthat/fixtures/rdf12/syntax",
  pattern = "\\.nt$",
  full.names = TRUE
)

stopifnot(length(files) > 0L)

# Evaluate syntax recognition -------------------------------------

results <- data.frame(
  file = basename(files),
  expected = !grepl("-bad-", basename(files), fixed = TRUE),
  parsed = vapply(files, function(f) {
    tryCatch(
      {
        parse_ntriples(f)
        TRUE
      },
      error = function(e) FALSE
    )
  }, logical(1)),
  row.names = NULL
)

results$pass <- results$expected == results$parsed

# Summarise conformance -------------------------------------------

table(results$pass)

table(
  expected = results$expected,
  parsed = results$parsed
)

# Identify unsupported or incorrectly accepted syntax -------------

results[!results$pass, ]
