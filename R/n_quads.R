#' Construct RDF statements in N-Quads syntax
#'
#' Construct individual RDF statements and collect unique
#' serialised statements representing an RDF dataset,
#' including named graph membership.
#'
#' @details
#' N-Quads extends N-Triples with an optional graph name.
#' A statement without a graph name belongs to the default graph.
#' A named graph may be identified by an IRI or a blank node.
#'
#' Use `n_quad()` to construct individual statements.
#' Subject, predicate and object terms follow the same positional
#' requirements and conversion rules as [n_triple()].
#'
#' The graph name must be an IRI or blank node.
#' A literal cannot be used as a graph name.
#' Supplying `g = NULL` produces a statement in the default graph
#' that is also valid N-Triples syntax.
#'
#' Use `n_quads()` to collect statements and remove identical
#' character strings. Statements with identical subjects,
#' predicates and objects but different graph names are retained.
#' Default graph statements are distinct from statements in
#' named graphs.
#'
#' Deduplication is lexical rather than semantic. The collection
#' function does not reparse or validate its input, reconcile
#' blank nodes or compare RDF datasets for equivalence.
#'
#' Graph names identify graph membership. They do not, by
#' themselves, establish provenance, authorship, assertion
#' authority or access rights.
#'
#' @param quads A character vector of N-Quads statements.
#' @param s Subject IRI or blank node.
#' @param p Predicate IRI, or `"a"` for `rdf:type`.
#' @param o Object IRI, blank node, literal or supported R scalar.
#' @param g Graph IRI or blank node. `NULL` represents the default graph.
#' @return `n_quad()` returns a character scalar containing
#'   an RDF statement in N-Quads syntax.
#'   `n_quads()` returns a character vector of unique statements.
#' @seealso [n_triples()], [n_triple()], [rdf_term()], [iri()],
#'   [blank_node()], [rdf_literal()], [parse_rdf_statements()]
#' @references
#' W3C. [RDF 1.1 N-Quads](https://www.w3.org/TR/n-quads/).
#'
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#' @export
#'
#' @examples
#' s <- iri("urn:example:dataset")
#' p <- iri("http://purl.org/dc/terms/title")
#' o <- rdf_literal("Growth of Orange Trees")
#'
#' # The same triple in two named graphs
#' q1 <- n_quad(s, p, o, iri("urn:example:graph1"))
#' q2 <- n_quad(s, p, o, iri("urn:example:graph2"))
#'
#' # The same triple in the default graph
#' q3 <- n_quad(s, p, o)
#'
#' # Preserve graph membership while removing duplicates
#' n_quads(c(q1, q2, q3, q1))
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
