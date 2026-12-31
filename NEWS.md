# ntriples 0.1.4

* Revised the function reference documentation to clarify
  supported inputs, return values and representational limitations.
* Expanded the tutorial documentation with vignettes on RDF terms,
  RDF statements, resource identification and statistical computing.
* Revised the introductory vignette and README to demonstrate
  RDF serialisation and parsing using familiar R workflows.
* Reorganised the package website to improve the discoverability
  of tutorials and function reference documentation.
* Improved code maintainability by reducing cyclomatic complexity,
  separating internal responsibilities and addressing lint findings,
  without changing the public API or intended RDF processing behaviour.
* Achieved 100% test coverage and passed R CMD check with no errors,
  warnings or notes on Windows.

# ntriples 0.1.3

- Added `expand_identifier()` for explicit expansion of supported DOI, ARK and Wikidata identifier prefixes.
- Extended automatic IRI recognition to HTTP, HTTPS, FTP, URN and MAILTO identifiers using conservative structural and lexical checks.
- Added regression tests for identifier recognition, ambiguous character values and explicit literal construction.
- Revised the function reference documentation, README and pkgdown reference index to reflect N-Triples and N-Quads support.
- Updated package metadata and citation information.

# ntriples 0.1.2

- Added `n_quad()` and `n_quads()` for constructing and collecting RDF statements in N-Quads syntax, supporting default and named graphs.
- Added `parse_rdf_statements()` for parsing RDF 1.1 N-Triples and N-Quads into a common tabular representation.
- Extended the full tabular representation with graph identifiers and graph term types.
- Retained `parse_ntriples()` as an N-Triples-specific interface to the general parser.
- Added `rdf_literal()` for explicit literal construction, datatype assignment and language tagging.
- Added `blank_node()` for explicit blank node construction.
- Restricted the interpretation of the Turtle shorthand `a` as `rdf:type` to the predicate position of RDF statements.
- Corrected the serialisation of infinite numeric values to use the XSD lexical forms `INF` and `-INF`.
- Introduced shared internal RDF grammar and statement construction functions to reduce duplication and improve consistency.
- Added 87 W3C RDF 1.1 N-Quads syntax test cases.
- Added regression tests for graph membership, RDF term types, literal lexical preservation and statement round trips.

# ntriples 0.1.1

- Added `parse_ntriples()` for parsing RDF 1.1 N-Triples into compact or full tabular representations.
- Added RDF character and Unicode escape decoding.
- Added W3C RDF 1.1 syntax fixtures and regression tests.
- Embedded NUL characters are retained as Unicode escape sequences with a warning due to R character string limitations.

# ntriples 0.1.0 (CRAN release candidate)

The `ntriples` package extracts RDF N-Triples serialisation functionality originally developed for the CRAN and rOpenSci package [`dataset`](https://docs.ropensci.org/dataset/) into a standalone, lightweight R utility.

Separating RDF serialisation from dataset management makes this functionality reusable by other R packages and applications without requiring the higher-level data structures or dependencies of `dataset`. The package supports interoperable metadata and provenance for datasets, visualisations, and other resources created in R.

### Features

- Serialise R scalar values as RDF terms, including typed XSD literals, IRIs and blank nodes.
- Construct and collect RDF N-Triples statements with `n_triple()` and `n_triples()`.
- Validate absolute IRIs using `iri()`.
- Serialise `utils::person()` objects as agents using PROV-O or FOAF.
- Support standard RDF vocabularies without introducing ontology-specific dependencies.

The package provides a minimal foundation for exchanging RDF metadata between R and other systems, while leaving higher-level data modelling to packages such as `dataset`.
