#' Construct and collect RDF triples
#'
#' @param triples A character vector of serialised RDF triples.
#' @param s Subject: an IRI or blank node.
#' @param p Predicate: an IRI or `"a"` as shorthand for `rdf:type`.
#' @param o Object: an IRI, blank node, RDF literal or supported R scalar.
#' @return `n_triple()` returns a character scalar containing an RDF triple.
#'   `n_triples()` returns a character vector without duplicates.
#' @details
#' The `n_triple()` function constructs a statement in N-Triples syntax,
#' using [rdf_term()] to serialise its components.
#'
#' The `n_triples()` function removes duplicate character strings.
#' It does not validate statements or establish RDF equivalence.
#'
#' See `vignette("rdf-statements", package = "ntriples")` for
#' statement construction, parsing and round-trip examples.
#' @seealso [rdf_term()], [n_quads()], [parse_ntriples()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#' @export
#' @examples
#' s <- iri("urn:example:orange:observation:1")
#' ns <- "urn:example:orange:"
#'
#' statements <- c(
#'   n_triple(s, "a", paste0(ns, "Observation")),
#'   n_triple(s, paste0(ns, "age"), datasets::Orange$age[1]),
#'   n_triple(
#'     s, paste0(ns, "circumference"),
#'     datasets::Orange$circumference[1]
#'   )
#' )
#'
#' triples <- n_triples(c(statements, statements[1]))
#' triples
#' parse_ntriples(triples)
n_triples <- function(triples) {
  unique(triples)
}

#' @rdname n_triples
#' @export
n_triple <- function(s, p, o) {
  rdf_statement(s, p, o, caller = "n_triple")
}
n_triples <- function(triples) {
  unique(triples)
}

#' @rdname n_triples
#' @export
n_triple <- function(s, p, o) {
  rdf_statement(s, p, o, caller = "n_triple")
}
