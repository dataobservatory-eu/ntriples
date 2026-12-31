
<!-- README.md is generated from README.Rmd. Please edit that file -->

# The ntriples R package <a href="https://ntriples.dataobservatory.eu/"><img src="man/figures/logo.png" align="right" height="139" alt="ntriples logo" /></a>

<!-- badges: start -->

[![REPREX](https://img.shields.io/badge/technology-reprex-4EC0E4.svg)](https://reprex.nl/)
[![dataobservatory](https://img.shields.io/badge/ecosystem-dataobservatory.eu-3EA135.svg)](https://dataobservatory.eu/)
[![R-CMD-check](https://github.com/dataobservatory-eu/ntriples/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/dataobservatory-eu/ntriples/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/dataobservatory-eu/ntriples/graph/badge.svg)](https://app.codecov.io/gh/dataobservatory-eu/ntriples)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25644065.svg)](https://doi.org/10.5281/zenodo.25644065)

<!-- badges: end -->

## Overview

The `ntriples` package provides lightweight tools for reading and
writing Resource Description Framework (RDF) statements directly in R,
without external runtime package dependencies.

RDF is a standard for representing resources, their properties and
relationships. It enables information created in R to be exchanged with
applications that do not understand R objects.

The package supports:

- Construction of IRIs, blank nodes and typed or language-tagged
  literals.
- Serialisation of RDF statements in N-Triples and N-Quads syntax.
- Parsing RDF statements into tidy data frames.
- Explicit expansion of established DOI, ARK and Wikidata identifier
  prefixes.
- Description of authors and contributors using PROV-O or FOAF.

Originally developed as part of the
[dataset](https://docs.ropensci.org/dataset/) package, `ntriples`
separates RDF parsing and serialisation from higher-level statistical
information modelling, graph management, persistent storage and semantic
inference.

It provides a reusable foundation for interoperable statistical
computing, research data exchange and other RDF-based workflows.

## Installation

Install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("dataobservatory-eu/ntriples@devel")
```

## Minimal example

The familiar `Orange` dataset contains measurements of the circumference
of orange trees as they grow.

``` r
library(ntriples)

observation <- datasets::Orange[1, ]
observation
#>   Tree age circumference
#> 1    1 118            30
```

We can describe the measured circumference as an RDF triple, consisting
of a subject, predicate and object.

``` r
s <- iri("urn:example:orange:observation:1")
p <- iri("urn:example:orange:circumference")

statement <- n_triple(s, p, observation$circumference)
cat(statement)
#> <urn:example:orange:observation:1> <urn:example:orange:circumference> "30"^^<http://www.w3.org/2001/XMLSchema#double> .
```

The identifiers are illustrative. In an interoperable application, they
would be selected according to the information model and vocabularies
used for exchange.

We can parse the statement back into a data frame:

``` r
parsed <- parse_ntriples(statement)
parsed[c("o", "o_type", "o_datatype")]
#>    o  o_type                              o_datatype
#> 1 30 literal http://www.w3.org/2001/XMLSchema#double
```

Literal lexical values remain character strings. Conversion to native R
values is a separate operation.

``` r
as.numeric(parsed$o)
#> [1] 30
```

## RDF terms and identifiers

RDF distinguishes resource identifiers from literal values. The package
uses R’s native type system to construct typed RDF literals.

``` r
rdf_term(42L)
#> [1] "\"42\"^^<http://www.w3.org/2001/XMLSchema#integer>"
rdf_term(42)
#> [1] "\"42\"^^<http://www.w3.org/2001/XMLSchema#double>"
rdf_term(TRUE)
#> [1] "\"true\"^^<http://www.w3.org/2001/XMLSchema#boolean>"
rdf_term(as.Date("2026-01-01"))
#> [1] "\"2026-01-01\"^^<http://www.w3.org/2001/XMLSchema#date>"
rdf_literal("42")
#> [1] "\"42\"^^<http://www.w3.org/2001/XMLSchema#string>"
```

Explicit constructors distinguish resource identifiers from literal
content and support multilingual descriptions.

``` r
rdf_term(iri("urn:example:tree:1"))
#> [1] "<urn:example:tree:1>"
rdf_term(blank_node("tree1"))
#> [1] "_:tree1"
rdf_literal("Dwelling", language = "en")
#> [1] "\"Dwelling\"@en"
rdf_literal("Lakóház", language = "hu")
#> [1] "\"Lakóház\"@hu"
```

Established identifier prefixes can be expanded explicitly.

``` r
expand_identifier(c(
  "doi:10.18637/jss.v059.i10",
  "wd:Q42",
  "wdt:P31"
))
#> [1] "https://doi.org/10.18637/jss.v059.i10"  
#> [2] "http://www.wikidata.org/entity/Q42"     
#> [3] "http://www.wikidata.org/prop/direct/P31"
```

Identifier expansion does not require an internet connection and does
not perform authority reconciliation or resolution.

## Named graphs

N-Quads extends N-Triples with an optional graph name. The same triple
can occur in multiple named graphs or in the default graph.

``` r
quads <- n_quads(c(
  n_quad(s, p, observation$circumference),
  n_quad(s, p, observation$circumference, "urn:example:graph1"),
  n_quad(s, p, observation$circumference, "urn:example:graph2")
))

cat(quads, sep = "\n")
#> <urn:example:orange:observation:1> <urn:example:orange:circumference> "30"^^<http://www.w3.org/2001/XMLSchema#double> .
#> <urn:example:orange:observation:1> <urn:example:orange:circumference> "30"^^<http://www.w3.org/2001/XMLSchema#double> <urn:example:graph1> .
#> <urn:example:orange:observation:1> <urn:example:orange:circumference> "30"^^<http://www.w3.org/2001/XMLSchema#double> <urn:example:graph2> .
```

The general parser accepts both N-Triples and N-Quads.

``` r
parsed_quads <- parse_rdf_statements(quads, compact = FALSE)
parsed_quads[c("o", "g", "g_type")]
#>    o                  g g_type
#> 1 30               <NA>   <NA>
#> 2 30 urn:example:graph1    iri
#> 3 30 urn:example:graph2    iri
```

Graph membership is preserved independently of the subject, predicate
and object. Its interpretation depends on the information model of the
application.

## Reading and writing RDF files

Serialised statements can be saved using ordinary R file operations and
read back with the package parsers.

``` r
rdf_file <- tempfile(fileext = ".nq")

writeLines(enc2utf8(quads), rdf_file, useBytes = TRUE)

identical(
  parse_rdf_statements(rdf_file),
  parse_rdf_statements(quads)
)
#> [1] TRUE

unlink(rdf_file)
```

## Standards and scope

The package targets the W3C specifications for [RDF 1.1
N-Triples](https://www.w3.org/TR/n-triples/) and [RDF 1.1
N-Quads](https://www.w3.org/TR/n-quads/). The parsers are tested against
the corresponding W3C syntax test suites.

The package preserves RDF term information, including literal lexical
forms, datatypes, language tags and graph membership, rather than the
original textual presentation.

Turtle, TriG, RDF 1.2 triple terms, graph canonicalisation, ontology
alignment, semantic inference and persistent graph storage are outside
the scope of the package.

## Documentation

The package documentation is organised into five tutorials:

| Article | Topics |
|----|----|
| [Getting started](https://ntriples.dataobservatory.eu/articles/intro.html) | First RDF statements in R |
| [RDF terms](https://ntriples.dataobservatory.eu/articles/rdf-terms.html) | Native R types, literals, IRIs and blank nodes |
| [RDF statements](https://ntriples.dataobservatory.eu/articles/rdf-statements.html) | Serialisation, parsing and round trips |
| [Resource identification](https://ntriples.dataobservatory.eu/articles/resource-identification.html) | Persistent identifiers and referential interoperability |
| [Statistical computing](https://ntriples.dataobservatory.eu/articles/statistical-computing.html) | Statistical information models, metadata and provenance |

See the complete [function
reference](https://ntriples.dataobservatory.eu/reference/) for supported
inputs, return values and executable examples.

## Related software

The [dataset](https://docs.ropensci.org/dataset/) package supports
semantically enriched data frames, statistical metadata and
interoperable dataset exchange.

The [rdflib](https://CRAN.R-project.org/package=rdflib) and
[redland](https://CRAN.R-project.org/package=redland) packages provide
complementary RDF processing capabilities.

## Contributing

Contributions, suggestions and bug reports are welcome.

- Read the [contribution
  guidelines](https://github.com/dataobservatory-eu/ntriples/blob/devel/CONTRIBUTING.md).
- Report problems or propose improvements through [GitHub
  issues](https://github.com/dataobservatory-eu/ntriples/issues).
- Please follow the project’s [Code of
  Conduct](https://github.com/dataobservatory-eu/ntriples/blob/devel/CODE_OF_CONDUCT.md).

## Citation

If you use `ntriples` in research or software development, please cite
the package:

> Antal, D. (2026). *ntriples: Parse and Serialise RDF N-Triples and
> N-Quads*. R package. <https://doi.org/10.5281/zenodo.25644065>

For version-specific reproducibility, please also record the package
version used in your work.

``` r
citation("ntriples")
toBibtex(citation("ntriples"))
```
