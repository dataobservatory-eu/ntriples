#' Construct RDF blank node identifiers
#'
#' Perform lexical checks on blank node labels and assign the
#' `blank_node` class.
#'
#' @details
#' Supply blank node labels without the `"_:"` prefix used in
#' N-Triples and N-Quads serialisation.
#'
#' Blank nodes represent RDF resources without an assigned IRI.
#' Their labels are local identifiers used in a serialisation
#' or processing context, rather than globally persistent
#' resource identifiers.
#'
#' Reusing a blank node label within the same RDF document
#' identifies the same blank node. Identical labels in independently
#' produced RDF documents do not necessarily identify the same
#' resource.
#'
#' This function does not generate unique identifiers, manage
#' blank node scope or reconcile blank nodes across documents.
#' The caller is responsible for avoiding unintended label
#' collisions when combining independently produced statements.
#'
#' @param x A character vector of blank node labels without
#'   missing values or the `"_:"` prefix.
#' @return A character vector with class `blank_node`.
#' @seealso [iri()], [rdf_term()], [n_triple()], [n_quad()]
#' @references
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#' @export
#'
#' @examples
#' blank_node("node1")
#' blank_node(c("node1", "node2"))
#' rdf_term(blank_node("node1"))
#'
#' node <- blank_node("person1")
#'
#' n_triples(c(
#'   n_triple(node, "a", "http://xmlns.com/foaf/0.1/Person"),
#'   n_triple(node, "http://xmlns.com/foaf/0.1/name", "Jane Doe")
#' ))
blank_node <- function(x) {
  if (!is.character(x) || anyNA(x)) {
    stop("blank_node(): x must be a non-missing character vector.")
  }

  pattern <- paste0("\\A", rdf_grammar()$blank, "\\z")
  labels <- paste0(rep("_:", length(x)), x)

  if (any(!grepl(pattern, labels, perl = TRUE))) {
    stop("blank_node(): invalid blank node identifier.")
  }

  structure(x, class = c("blank_node", "character"))
}
