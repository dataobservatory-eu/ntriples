# data-raw/download-w3c-fixtures.R

destination <- "tests/testthat/fixtures"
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

# Copy the N-Triples test suites
sources <- c(
  rdf11 = "rdf/rdf11/rdf-n-triples",
  rdf12 = "rdf/rdf12/rdf-n-triples"
)

for (version in names(sources)) {
  source <- file.path(root, sources[[version]])
  target <- file.path(destination, version)

  stopifnot(dir.exists(source))

  dir.create(target, showWarnings = FALSE)

  copied <- file.copy(
    list.files(source,
      full.names = TRUE, all.files = TRUE,
      no.. = TRUE
    ),
    target,
    recursive = TRUE,
    overwrite = TRUE
  )

  stopifnot(all(copied))
}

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
    "# W3C N-Triples test fixtures",
    "",
    "Source: https://github.com/w3c/rdf-tests",
    paste("Retrieved:", Sys.Date()),
    "",
    "Official RDF 1.1 and RDF 1.2 N-Triples test suites.",
    "Upstream directory structures and filenames are preserved."
  ),
  file.path(destination, "README.md")
)

unlink(c(archive, extracted), recursive = TRUE)
list.files("tests/testthat/fixtures", recursive = TRUE)


fixtures <- "tests/testthat/fixtures"

unlink(
  file.path(fixtures, c(
    "rdf11/reports",
    "rdf11/TESTS.tar.gz",
    "rdf11/TESTS.zip",
    "rdf12/reports"
  )),
  recursive = TRUE
)
