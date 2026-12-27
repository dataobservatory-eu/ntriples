#' Expand established identifier prefixes
#'
#' Expand explicitly prefixed identifiers into absolute IRIs
#' using established namespace and resolver conventions.
#'
#' @details
#' Expansion requires both a recognised prefix and a matching
#' identifier structure. The following prefixes are supported:
#'
#' | Prefix | Identifier or namespace |
#' |--------|-------------------------|
#' | doi: or DOI: | Digital Object Identifier |
#' | ark: | Archival Resource Key |
#' | wd: | Wikidata item or property |
#' | wdt: | Wikidata direct property |
#' | p: | Wikidata statement property |
#' | ps: | Wikidata statement value property |
#' | pq: | Wikidata qualifier property |
#' | pr: | Wikidata reference property |
#' | wds: | Wikidata statement identifier |
#'
#' DOI prefix recognition is case-insensitive. Other supported
#' prefixes are case-sensitive.
#'
#' DOI identifiers are expanded using `https://doi.org/`.
#' ARK identifiers are expanded using `https://n2t.net/`.
#' Wikidata identifiers are expanded using the corresponding
#' RDF namespaces under `http://www.wikidata.org/`.
#'
#' Unprefixed identifiers, unrecognised prefixes and identifiers
#' with unmatched structures are returned unchanged. Existing
#' absolute HTTP and HTTPS IRIs are also preserved.
#'
#' Expansion is deterministic and does not perform identifier
#' discovery, reconciliation, registration or resolution.
#' Recognition patterns are conservative heuristics rather than
#' comprehensive identifier validators.
#'
#' Expansion is an explicit operation and is not automatically
#' performed by [rdf_term()].
#'
#' @param x A character vector of identifiers.
#' @return A character vector of the same length as `x`.
#'   Missing and unrecognised values are preserved.
#' @seealso [iri()], [rdf_term()]
#' @references
#' [DOI Foundation](https://www.doi.org/).
#'
#' [ARK Alliance](https://arks.org/).
#'
#' [Wikibase RDF Dump Format](
#' https://www.mediawiki.org/wiki/Wikibase/Indexing/RDF_Dump_Format).
#' @export
#'
#' @examples
#' expand_identifier(c(
#'   "doi:10.5281/zenodo.123456",
#'   "DOI:10.1234/example",
#'   "ark:/12345/abc",
#'   "wd:Q42",
#'   "wd:P31",
#'   "wdt:P31",
#'   "ps:P31",
#'   "pq:P580"
#' ))
#'
#' # Unprefixed identifiers remain unchanged
#' expand_identifier(c("Q42", "P31", "10.1234/example"))
#'
#' # Compose identifier expansion with RDF term construction
#' rdf_term(expand_identifier("wd:Q42"))
#' rdf_term(expand_identifier("doi:10.5281/zenodo.123456"))
#'
#' # Expansion is idempotent
#' x <- expand_identifier("wd:Q42")
#' identical(expand_identifier(x), x)
expand_identifier <- function(x) {
  if (!is.character(x)) {
    stop("expand_identifier(): x must be a character vector.")
  }

  patterns <- c(
    "(?i)^doi:(10\\.[0-9]{4,}/\\S+)$",
    "^ark:(/[0-9]{5,}/\\S+)$",
    "^wd:([QP][1-9][0-9]*)$",
    "^wdt:(P[1-9][0-9]*)$",
    "^p:(P[1-9][0-9]*)$",
    "^ps:(P[1-9][0-9]*)$",
    "^pq:(P[1-9][0-9]*)$",
    "^pr:(P[1-9][0-9]*)$",
    "^wds:([QP][1-9][0-9]*-[A-Fa-f0-9-]+)$"
  )

  replacements <- c(
    "https://doi.org/\\1",
    "https://n2t.net/ark:\\1",
    "http://www.wikidata.org/entity/\\1",
    "http://www.wikidata.org/prop/direct/\\1",
    "http://www.wikidata.org/prop/\\1",
    "http://www.wikidata.org/prop/statement/\\1",
    "http://www.wikidata.org/prop/qualifier/\\1",
    "http://www.wikidata.org/prop/reference/\\1",
    "http://www.wikidata.org/entity/statement/\\1"
  )

  for (i in seq_along(patterns)) {
    x <- sub(patterns[i], replacements[i], x, perl = TRUE)
  }

  x
}
