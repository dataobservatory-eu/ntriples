# Contributing to ntriples

Contributions, bug reports and suggestions are welcome.

Please use the
[GitHub issue tracker](https://github.com/dataobservatory-eu/ntriples/issues)
to report problems or discuss proposed changes.

## Repository structure

The repository follows the standard R package structure described
in [Writing R Extensions](https://cran.r-project.org/doc/manuals/R-exts.html)
and [R Packages](https://r-pkgs.org/).

- `R/`: package implementation and roxygen2 documentation.
- `man/`: generated function reference documentation.
- `tests/testthat/`: unit tests and regression tests.
- `vignettes/`: tutorials and methodological documentation.
- `inst/`: installed package resources.
- `paper/`: research software manuscript.

## Development guidelines

The package follows the
[rOpenSci development guide](https://devguide.ropensci.org/).

Contributions should preserve the lightweight scope of the
package and its separation of RDF serialisation from semantic
interpretation, graph management and persistent storage.

Prefer small, reviewable changes that preserve existing public
interfaces. Avoid introducing dependencies unless they provide
a demonstrable benefit.

## Testing

Bug fixes and new functionality should include appropriate
unit tests using `testthat`.

Tests should be deterministic and should not require external
services or internet access.

Where applicable, test RDF term preservation, lexical forms,
graph membership and round-trip behaviour.

Run the package tests and checks before submitting changes:

```r
devtools::test()
devtools::check()
```

## Documentation

Function reference documentation is maintained using `roxygen2`
in the corresponding source files in `R/`.

Do not edit generated files in `man/` or `NAMESPACE` directly.

Regenerate the documentation with:

```r
devtools::document()
```

Function examples should be short, executable and self-contained.
Longer explanations and workflows belong in the vignettes.

The repository README is generated from `README.Rmd`:

```r
devtools::build_readme()
```

The package website can be built locally with:

```r
pkgdown::build_site()
```

## Standards and scope

The package targets RDF 1.1 N-Triples and N-Quads.

Changes affecting RDF syntax should be consistent with the
corresponding W3C specifications and syntax test cases.

The package does not attempt automatic ontology alignment,
authority reconciliation, RDF entailment or graph canonicalisation.

## Code of Conduct

All contributors are expected to follow the project's
[Code of Conduct](CODE_OF_CONDUCT.md).
