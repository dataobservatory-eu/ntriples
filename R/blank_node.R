#' Construct RDF blank node identifiers
#'
#' Validate character identifiers and represent them as RDF blank nodes.
#' Identifiers are supplied without the serialization prefix "_:".
#'
#' @param x A character vector of blank node identifiers without
#'   missing values.
#'
#' @return A character vector of class `blank_node`.
#' @export
#'
#' @examples
#' blank_node("node1")
#' blank_node(c("node1", "node2"))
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
