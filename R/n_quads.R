#' Create N-Quads
#'
#' Construct RDF statements in N-Quads syntax and collect them into
#' RDF datasets while preserving graph membership.
#'
#' Use `n_quad()` to construct individual statements and `n_quads()`
#' to collect statements and remove duplicates.
#'
#' N-Quads extends N-Triples with an optional graph name.
#' An omitted graph name represents the default graph.
#' See the [W3C N-Quads specification](https://www.w3.org/TR/n-quads/).
#'
#' @param quads A character vector of statements created with
#'   `n_quad()`.
#' @param s Subject IRI or blank node.
#' @param p Predicate IRI, or `"a"` for `rdf:type`.
#' @param o Object IRI, blank node, literal, or supported R scalar.
#' @param g Graph IRI or blank node. `NULL` represents the default graph.
#'
#' @return `n_quad()` returns a character scalar containing an RDF
#'   statement. `n_quads()` returns a character vector of unique
#'   statements in N-Quads syntax.
#'
#' @seealso [n_triples()], [n_triple()], [rdf_term()], [iri()],
#'   [blank_node()], [rdf_literal()]
#'
#' @examples
#' q1 <- n_quad(
#'   "https://example.org/s", "a",
#'   iri("urn:example:Class"), iri("urn:example:graph")
#' )
#'
#' q2 <- n_quad(
#'   iri("urn:example:dataset"),
#'   "http://purl.org/dc/terms/title",
#'   "Growth of Orange Trees",
#'   iri("urn:example:metadata")
#' )
#'
#' q3 <- n_quad(
#'   iri("urn:example:dataset"),
#'   "http://purl.org/dc/terms/title",
#'   "Growth of Orange Trees"
#' )
#'
#' n_quads(c(q1, q2, q3, q1))
#' @export
n_quads <- function(quads) {
  unique(quads)
}


#' @rdname n_quads
#' @export
n_quad <- function(s, p, o, g = NULL) {
  rdf_statement(s, p, o, g = g, caller = "n_quad")
}
