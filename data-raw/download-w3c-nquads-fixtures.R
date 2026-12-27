destination <- "tests/testthat/fixtures/rdf11/nquads"
dir.create(destination, recursive = TRUE, showWarnings = FALSE)

# Download the official W3C RDF test repository
archive <- tempfile(fileext = ".zip")
extracted <- tempfile()

download.file(
  "https://github.com/w3c/rdf-tests/archive/refs/heads/main.zip",
  destfile = archive,
  mode = "wb"
)

unzip(archive, exdir = extracted)

root <- file.path(extracted, "rdf-tests-main")
source <- file.path(root, "rdf/rdf11/rdf-n-quads")

stopifnot(dir.exists(source))

# Copy the N-Quads test suite
copied <- file.copy(
  list.files(source, full.names = TRUE, all.files = TRUE, no.. = TRUE),
  destination,
  recursive = TRUE,
  overwrite = TRUE
)

stopifnot(all(copied))

# Preserve upstream licence files
file.copy(
  list.files(
    root,
    pattern = "^(LICENSE|LICENCE|COPYING)",
    full.names = TRUE,
    ignore.case = TRUE
  ),
  destination,
  overwrite = TRUE
)

# Document provenance
writeLines(
  c(
    "# W3C N-Quads test fixtures",
    "",
    "Source: https://github.com/w3c/rdf-tests",
    "Directory: rdf/rdf11/rdf-n-quads",
    paste("Retrieved:", Sys.Date()),
    "",
    "Official RDF 1.1 N-Quads test suite.",
    "Upstream directory structure and filenames are preserved."
  ),
  file.path(destination, "README.md")
)

unlink(c(archive, extracted), recursive = TRUE)

list.files(destination, recursive = TRUE)
