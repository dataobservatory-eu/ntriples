#' Create N-Triples
#'
#' Create RDF triple statements to annotate your dataset with standard,
#' interoperable metadata.
#'
#' N-Triples is a line-based serialization format for RDF. It is easy to parse
#' and widely supported. For details, see the
#' [W3C RDF 1.2 N-Triples specification](https://www.w3.org/TR/rdf12-n-triples/).
#'
#' Use [`rdf_term()`] to serialize individual R values as RDF terms,
#' [`n_triple()`] to assemble a subject, predicate, and object into a
#' statement, and `n_triples()` to collect statements and remove duplicates.
#'
#' @param triples A character vector of N-Triples statements, created with
#'   [`n_triple()`].
#'
#' @return A character vector of unique N-Triple strings.
#'
#' @seealso [`rdf_term()`], [`n_triple()`], [`iri()`],
#'   [`person_triples()`]
#'
#' @examples
#' triple_1 <- n_triple(
#'   "http://example.org/show/218",
#'   "http://www.w3.org/2000/01/rdf-schema#label",
#'   "That Seventies Show"
#' )
#'
#' triple_2 <- n_triple(
#'   "http://example.org/show/218",
#'   "http://example.org/show/localName",
#'   '"Cette Série des Années Septante"@fr-be'
#' )
#'
#' n_triples(c(triple_1, triple_2, triple_1))
#'
#' @export

n_triples <- function(triples) {
  unique(triples)
}

#' @rdname n_triples
#' @export
n_triple <- function(s, p, o) {
  rdf_statement(s, p, o, caller = "n_triple")
}
