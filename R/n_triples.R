#' Expand established identifier prefixes
#'
#' Expand explicitly prefixed identifiers into absolute IRIs
#' using established namespace and resolver conventions.
#'
#' @param x A character vector of identifiers.
#' @return A character vector of the same length as `x`.
#'   Missing and unmatched values are preserved.
#' @details
#' Expansion requires a recognised prefix and matching identifier
#' structure.
#'
#' | Prefix | Identifier or namespace | IRI prefix |
#' |--------|-------------------------|------------|
#' | `doi:` | Digital Object Identifier | `https://doi.org/` |
#' | `ark:` | Archival Resource Key | `https://n2t.net/ark:` |
#' | `wd:` | Wikidata entity | `entity/` |
#' | `wdt:` | Direct property | `prop/direct/` |
#' | `p:` | Statement property | `prop/` |
#' | `ps:` | Statement value property | `prop/statement/` |
#' | `pq:` | Qualifier property | `prop/qualifier/` |
#' | `pr:` | Reference property | `prop/reference/` |
#' | `wds:` | Statement identifier | `entity/statement/` |
#'
#' Wikidata IRI prefixes are relative to `http://www.wikidata.org/`.
#' DOI prefix recognition is case-insensitive; other prefixes
#' are case-sensitive.
#'
#' Expansion is deterministic and idempotent. Recognition patterns
#' are conservative heuristics, not comprehensive validators.
#' No identifier resolution or reconciliation is performed.
#'
#' Expansion is not automatically performed by [rdf_term()].
#' See `vignette("resource-identification", package = "ntriples")`
#' for identifier namespaces and referential interoperability.
#' @seealso [iri()], [rdf_term()]
#' @references
#' [DOI Foundation](https://www.doi.org/).
#'
#' [ARK Alliance](https://arks.org/).
#'
#' [Wikibase RDF Dump Format](
#' https://www.mediawiki.org/wiki/Wikibase/Indexing/RDF_Dump_Format).
#' @export
#' @examples
#' # DOI, ARK and Wikidata identifiers
#' expand_identifier(c(
#'   "doi:10.18637/jss.v059.i10",
#'   "ark:/12345/example",
#'   "wd:Q42"
#' ))
#'
#' # Distinct Wikidata namespaces
#' expand_identifier(c("wd:P31", "wdt:P31", "p:P31", "ps:P31"))
#'
#' # Unqualified and unmatched identifiers remain unchanged
#' expand_identifier(c("Q42", "wd:42", "BDM 5746", NA_character_))
#'
#' # Compose expansion with RDF term construction
#' rdf_term(expand_identifier("wd:Q42"))
#'
#' # Expansion is idempotent
#' x <- expand_identifier("wd:Q42")
#' identical(expand_identifier(x), x)
n_triples <- function(triples) {
  unique(triples)
}

#' @rdname n_triples
#' @export
n_triple <- function(s, p, o) {
  rdf_statement(s, p, o, caller = "n_triple")
}
