#' Construct RDF statements in N-Triples syntax
#'
#' Construct individual RDF triples and collect unique serialised
#' statements representing an RDF graph.
#'
#' @details
#' N-Triples is a line-based RDF serialisation format in which
#' each statement contains a subject, predicate and object.
#'
#' Use `n_triple()` to construct individual statements.
#' The supplied values are converted to RDF terms using
#' [rdf_term()] and checked against the positional requirements
#' of RDF triples:
#'
#' - A subject must be an IRI or blank node.
#' - A predicate must be an IRI.
#' - An object may be an IRI, blank node or literal.
#'
#' The Turtle shorthand `"a"` is accepted in the predicate
#' position and expanded to the IRI of `rdf:type`. The resulting
#' statement uses N-Triples syntax rather than Turtle syntax.
#'
#' Use `n_triples()` to collect statements and remove identical
#' character strings. Deduplication is lexical: statements with
#' different serialisations are not compared for RDF equivalence.
#' The collection function does not reparse or validate its input.
#'
#' Use [n_quad()] and [n_quads()] when named graph membership
#' must be represented explicitly.
#'
#' @param triples A character vector of N-Triples statements.
#' @param s Subject IRI or blank node.
#' @param p Predicate IRI, or `"a"` for `rdf:type`.
#' @param o Object IRI, blank node, literal or supported R scalar.
#' @return `n_triple()` returns a character scalar containing
#'   an RDF triple in N-Triples syntax.
#'   `n_triples()` returns a character vector of unique statements.
#' @seealso [rdf_term()], [iri()], [blank_node()], [rdf_literal()],
#'   [n_quads()], [parse_ntriples()], [person_triples()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#' @export
#'
#' @examples
#' subject <- iri("https://example.org/show/218")
#'
#' triple_1 <- n_triple(
#'   subject, "http://www.w3.org/2000/01/rdf-schema#label",
#'   "That Seventies Show"
#' )
#'
#' triple_2 <- n_triple(
#'   subject, "http://example.org/show/localName",
#'   rdf_literal("Cette Série des Années Septante", language = "fr-be")
#' )
#'
#' triple_3 <- n_triple(
#'   subject, "a", "https://example.org/TelevisionProgramme"
#' )
#'
#' n_triples(c(triple_1, triple_2, triple_3, triple_1))
#'
#' # Preserve an identifier as literal content
#' n_triple(
#'   subject, "http://purl.org/dc/terms/identifier",
#'   rdf_literal("urn:example:218")
#' )
n_triples <- function(triples) {
  unique(triples)
}

#' @rdname n_triples
#' @export
n_triple <- function(s, p, o) {
  rdf_statement(s, p, o, caller = "n_triple")
}
