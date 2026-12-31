#' Construct RDF blank node identifiers
#'
#' Perform lexical checks on blank node labels and assign the
#' `blank_node` class.
#'
#' @param x A character vector of blank node labels without
#'   missing values or the `"_:"` prefix.
#' @return A character vector with class `blank_node`.
#' @details
#' Blank node labels are local identifiers. The function does
#' not generate unique labels or manage their scope across
#' independently produced RDF documents.
#'
#' See `vignette("rdf-terms", package = "ntriples")`
#' for blank node semantics and scope.
#' @seealso [iri()], [rdf_term()], [n_triple()], [n_quad()]
#' @references
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#' @export
#' @examples
#' blank_node(c("node1", "node2"))
#'
#' node <- blank_node("person1")
#' rdf_term(node)
#'
#' # Describe the same blank node in two statements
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
