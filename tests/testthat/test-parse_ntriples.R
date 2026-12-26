files <- list.files(
  file.path(fixtures, "rdf11"),
  pattern = "\\.nt$",
  full.names = TRUE
)

results <- data.frame(
  file = basename(files),
  expected = !grepl("-bad-", basename(files)),
  parsed = vapply(files, function(x) {
    tryCatch({
      parse_ntriples(x)
      TRUE
    }, error = function(e) FALSE)
  }, logical(1))
)

f <- file.path(
  fixtures, "rdf11/literal_ascii_boundaries.nt"
)

bytes <- readBin(f, "raw", n = file.size(f))

bytes
which(bytes == as.raw(0))

results$pass <- results$expected == results$parsed

table(results$pass)

results[!results$pass, ]
