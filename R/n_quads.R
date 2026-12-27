#' Create N-Quads
#'
#' Collect RDF statements in N-Quads syntax and remove duplicate
#' statements while preserving graph membership.
#'
#' @param quads A character vector of statements created with
#'   [n_quad()].
#'
#' @return A character vector of unique N-Quads statements.
#' @seealso [n_quad()], [n_triples()]
#' @export
#'
#' @examples
#' q1 <- n_quad(
#'   "https://example.org/s", "a",
#'   iri("urn:example:Class"), iri("urn:example:graph")
#' )
#' n_quads(c(q1, q1))
n_quads <- function(quads) {
  unique(quads)
}


#' Create a single N-Quads statement
#'
#' Assemble RDF terms into a statement in N-Quads syntax.
#' An omitted graph name represents the default graph.
#'
#' @param s Subject IRI or blank node.
#' @param p Predicate IRI, or `"a"` for `rdf:type`.
#' @param o Object IRI, blank node, literal, or supported R scalar.
#' @param g Graph IRI or blank node. NULL represents the default graph.
#'
#' @return A character scalar containing an N-Quads statement.
#' @seealso [n_quads()], [n_triple()], [rdf_term()]
#' @export
#'
#' @examples
#' n_quad(
#'   iri("urn:example:dataset"),
#'   "http://purl.org/dc/terms/title",
#'   "Growth of Orange Trees",
#'   iri("urn:example:metadata")
#' )
n_quad <- function(s, p, o, g = NULL) {
  rdf_statement(s, p, o, g = g, caller = "n_quad")
}
