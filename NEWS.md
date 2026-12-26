# ntriples 0.1.1

* Added `parse_ntriples()` for parsing RDF 1.1 N-Triples
  into compact or full tabular representations.
* Added RDF character and Unicode escape decoding.
* Added W3C RDF 1.1 syntax fixtures and regression tests.
* Embedded NUL characters are retained as Unicode escape
  sequences with a warning due to R character string limitations.

# ntriples 0.1.0 (CRAN release candidate)

The `ntriples` package extracts RDF N-Triples serialisation functionality originally developed for the CRAN and rOpenSci package [`dataset`](https://docs.ropensci.org/dataset/) into a standalone, lightweight R utility.

Separating RDF serialisation from dataset management makes this functionality reusable by other R packages and applications without requiring the higher-level data structures or dependencies of `dataset`. The package supports interoperable metadata and provenance for datasets, visualisations, and other resources created in R.

### Features

- Serialise R scalar values as RDF terms, including typed XSD literals, IRIs, and blank nodes.

- Construct and collect RDF N-Triples statements with `n_triple()` and `n_triples()`.

- Validate absolute IRIs using `iri()`.

- Serialise `utils::person()` objects as agents using PROV-O or FOAF.

- Support standard RDF vocabularies without introducing ontology-specific dependencies.

The package provides a minimal foundation for exchanging RDF metadata between R and other systems, while leaving higher-level data modelling to packages such as `dataset`.
