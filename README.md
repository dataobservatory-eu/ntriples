
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ntriples <img src="man/figures/logo.png" align="right" height="139" alt="ntriples logo" />

<!-- badges: start -->

[![REPREX](https://img.shields.io/badge/technology-reprex-4EC0E4.svg)](https://reprex.nl/)
[![dataobservatory](https://img.shields.io/badge/ecosystem-dataobservatory.eu-3EA135.svg)](https://github.com/dataobservatory-eu/)
[![R-CMD-check](https://github.com/dataobservatory-eu/ntriples/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dataobservatory-eu/ntriples/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/dataobservatory-eu/ntriples/graph/badge.svg)](https://app.codecov.io/gh/dataobservatory-eu/ntriples)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25644065.svg)](https://doi.org/10.5281/zenodo.25644065)
<!-- badges: end -->

The **Resource Description Framework (RDF)** is a World Wide Web
Consortium (W3C) standard for describing resources and their
relationships. It makes metadata, provenance information and semantic
assertions created in R understandable outside the R ecosystem.

**N-Triples** is a simple, line-based RDF serialisation format in which
each statement identifies a subject, predicate and object. **N-Quads**
extends this format with an optional graph name.

The `ntriples` package provides lightweight, dependency-minimal tools
for constructing RDF terms, serialising statements and parsing them into
structured data frames without requiring a full RDF library.

It separates RDF serialisation from higher-level semantic modelling,
graph management and inference, making its functionality reusable by
other R packages and applications.

## Installation

Install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("dataobservatory-eu/ntriples@devel")
```

## Example: Growth of orange trees

We describe the published dataset [*Draper–Smith (1998): Growth of
Orange Trees*](https://doi.org/10.5281/zenodo.14917851) using standard
RDF vocabularies. The observations themselves remain in R or can be
exported separately as CSV.

``` r
library(ntriples)

dataset_iri <- iri(
  expand_identifier("doi:10.5281/zenodo.14917851")
)

draper <- utils::person(
  given = "N.R.", family = "Draper", role = "cre",
  comment = c(VIAF = "84585260")
)
smith <- utils::person(given = "H.", family = "Smith", role = "cre")

draper_iri <- iri("http://viaf.org/viaf/84585260")
smith_id <- "_:smith"

prov <- "http://www.w3.org/ns/prov#"
dcat <- "http://www.w3.org/ns/dcat#"
dct <- "http://purl.org/dc/terms/"

triples <- n_triples(c(
  n_triple(dataset_iri, "a", paste0(dcat, "Dataset")),
  n_triple(dataset_iri, paste0(dct, "title"), "Growth of Orange Trees"),
  n_triple(dataset_iri, paste0(prov, "wasAttributedTo"), draper_iri),
  n_triple(dataset_iri, paste0(prov, "wasAttributedTo"), smith_id),
  person_triples(draper),
  person_triples(smith, subject = smith_id)
))

cat(triples, sep = "\n")
#> <https://doi.org/10.5281/zenodo.14917851> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/dcat#Dataset> .
#> <https://doi.org/10.5281/zenodo.14917851> <http://purl.org/dc/terms/title> "Growth of Orange Trees"^^<http://www.w3.org/2001/XMLSchema#string> .
#> <https://doi.org/10.5281/zenodo.14917851> <http://www.w3.org/ns/prov#wasAttributedTo> <http://viaf.org/viaf/84585260> .
#> <https://doi.org/10.5281/zenodo.14917851> <http://www.w3.org/ns/prov#wasAttributedTo> _:smith .
#> <http://viaf.org/viaf/84585260> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/prov#Agent> .
#> <http://viaf.org/viaf/84585260> <http://www.w3.org/2000/01/rdf-schema#label> "N.R. Draper"^^<http://www.w3.org/2001/XMLSchema#string> .
#> _:smith <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/prov#Agent> .
#> _:smith <http://www.w3.org/2000/01/rdf-schema#label> "H. Smith"^^<http://www.w3.org/2001/XMLSchema#string> .
```

The resulting metadata uses DCAT, Dublin Core Terms and PROV-O. It can
be exchanged with RDF-aware applications or parsed back into a data
frame for further processing in R.

``` r
parse_ntriples(triples)
#>                                         s
#> 1 https://doi.org/10.5281/zenodo.14917851
#> 2 https://doi.org/10.5281/zenodo.14917851
#> 3 https://doi.org/10.5281/zenodo.14917851
#> 4 https://doi.org/10.5281/zenodo.14917851
#> 5           http://viaf.org/viaf/84585260
#> 6           http://viaf.org/viaf/84585260
#> 7                                 _:smith
#> 8                                 _:smith
#>                                                 p
#> 1 http://www.w3.org/1999/02/22-rdf-syntax-ns#type
#> 2                  http://purl.org/dc/terms/title
#> 3       http://www.w3.org/ns/prov#wasAttributedTo
#> 4       http://www.w3.org/ns/prov#wasAttributedTo
#> 5 http://www.w3.org/1999/02/22-rdf-syntax-ns#type
#> 6      http://www.w3.org/2000/01/rdf-schema#label
#> 7 http://www.w3.org/1999/02/22-rdf-syntax-ns#type
#> 8      http://www.w3.org/2000/01/rdf-schema#label
#>                                   o s_type  o_type
#> 1 http://www.w3.org/ns/dcat#Dataset    iri     iri
#> 2            Growth of Orange Trees    iri literal
#> 3     http://viaf.org/viaf/84585260    iri     iri
#> 4                           _:smith    iri   blank
#> 5   http://www.w3.org/ns/prov#Agent    iri     iri
#> 6                       N.R. Draper    iri literal
#> 7   http://www.w3.org/ns/prov#Agent  blank     iri
#> 8                          H. Smith  blank literal
#>                                o_datatype
#> 1                                    <NA>
#> 2 http://www.w3.org/2001/XMLSchema#string
#> 3                                    <NA>
#> 4                                    <NA>
#> 5                                    <NA>
#> 6 http://www.w3.org/2001/XMLSchema#string
#> 7                                    <NA>
#> 8 http://www.w3.org/2001/XMLSchema#string
```

To save the statements as a portable RDF file:

``` r
writeLines(triples, "orange-provenance.nt", useBytes = TRUE)
```

## Named graphs

N-Quads allows statements to retain their graph membership during
exchange. For example, descriptive metadata and provenance assertions
can be placed in separate named graphs.

``` r
quads <- n_quads(c(
  n_quad(dataset_iri, paste0(dct, "title"),
         "Growth of Orange Trees", "urn:orange:metadata"),
  n_quad(dataset_iri, paste0(prov, "wasAttributedTo"),
         draper_iri, "urn:orange:provenance")
))

parse_rdf_statements(quads)
#>                                         s
#> 1 https://doi.org/10.5281/zenodo.14917851
#> 2 https://doi.org/10.5281/zenodo.14917851
#>                                           p                             o
#> 1            http://purl.org/dc/terms/title        Growth of Orange Trees
#> 2 http://www.w3.org/ns/prov#wasAttributedTo http://viaf.org/viaf/84585260
#>   s_type  o_type                              o_datatype                     g
#> 1    iri literal http://www.w3.org/2001/XMLSchema#string   urn:orange:metadata
#> 2    iri     iri                                    <NA> urn:orange:provenance
#>   g_type
#> 1    iri
#> 2    iri
```

The general parser accepts both N-Triples and N-Quads, preserving RDF
term types, literal lexical forms, datatypes, language tags and graph
membership in a common tabular representation.

## Standards and conformance

The package implements [RDF 1.1
N-Triples](https://www.w3.org/TR/n-triples/) and [RDF 1.1
N-Quads](https://www.w3.org/TR/n-quads/). The parsers are tested against
the corresponding W3C syntax test suites, comprising 72 N-Triples and 87
N-Quads test cases.

Extensions introduced in RDF 1.2, currently under standardisation by the
W3C, are not yet supported.

## Documentation

See the [function
reference](https://ntriples.dataobservatory.eu/reference/) for RDF term
construction, identifier expansion, typed literals, language tags,
statement serialisation and parsing.

For an introduction to RDF metadata and provenance in R:

``` r
vignette("intro", package = "ntriples")
```

## Citation

If you use `ntriples` in research or software development, please cite
the package:

> Antal, D. (2026). *ntriples: Parse and Serialise RDF N-Triples and
> N-Quads*. R package. <https://doi.org/10.5281/zenodo.25644065>

The DOI identifies the software across its archived versions. For
version-specific reproducibility, please also record the package version
used in your work.

To obtain the citation in R or BibTeX format:

``` r
citation("ntriples")
toBibtex(citation("ntriples"))
```
