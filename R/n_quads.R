#' Construct and collect RDF quads
#'
#' Construct individual RDF statements in N-Quads syntax
#' or collect unique serialised statements, preserving
#' named graph membership.
#'
#' @param quads A character vector of N-Quads statements.
#' @param s Subject IRI or blank node.
#' @param p Predicate IRI, or `"a"` for `rdf:type`.
#' @param o Object IRI, blank node, literal or supported R scalar.
#' @param g Graph IRI or blank node. `NULL` represents the default graph.
#' @return `n_quad()` returns a character scalar containing
#'   a serialised RDF statement.
#'   `n_quads()` returns a character vector of unique statements.
#' @details
#' Subject, predicate and object terms follow the same rules
#' as [n_triple()]. The optional graph name must be an IRI
#' or blank node, not a literal.
#'
#' The `n_quads()` function removes identical character strings
#' without parsing or validating them. Statements with different
#' graph names remain distinct.
#'
#' Graph membership does not itself establish provenance,
#' authorship, assertion authority or access rights.
#'
#' See `vignette("rdf-statements", package = "ntriples")` for
#' construction, parsing and round-trip examples.
#' @seealso [n_triples()], [n_triple()], [rdf_term()], [iri()],
#'   [blank_node()], [rdf_literal()], [parse_rdf_statements()]
#' @references
#' W3C. [RDF 1.1 N-Quads](https://www.w3.org/TR/n-quads/).
#'
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#' @export
#' @examples
#' s <- iri("urn:example:orange:observation:1")
#' p <- iri("urn:example:orange:circumference")
#' o <- datasets::Orange$circumference[1]
#'
#' # The same triple in two named graphs
#' q1 <- n_quad(s, p, o, iri("urn:example:graph1"))
#' q2 <- n_quad(s, p, o, iri("urn:example:graph2"))
#'
#' # The same triple in the default graph
#' q3 <- n_quad(s, p, o)
#'
#' # Remove lexical duplicates while retaining graph membership
#' quads <- n_quads(c(q1, q2, q3, q1))
#' quads
#'
#' # Inspect graph membership in R
#' parsed <- parse_rdf_statements(quads)
#' parsed[c("o", "g", "g_type")]
#'
#' # Default graph statements are valid N-Triples
#' identical(n_quad(s, p, o), n_triple(s, p, o))
#'
#' # A blank node can identify a named graph
#' n_quad(s, p, o, blank_node("graph1"))
n_quads <- function(quads) {
  unique(quads)
}

#' @rdname n_quads
#' @export
n_quad <- function(s, p, o, g = NULL) {
  rdf_statement(s, p, o, g = g, caller = "n_quad")
}
