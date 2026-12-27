#' Convert an R scalar to an RDF term
#'
#' Serialize an R scalar as an RDF term. Explicitly constructed IRIs,
#' blank nodes and valid serialized RDF terms are recognised.
#' HTTP and HTTPS URLs are automatically interpreted as IRIs.
#' Other scalar values are serialized as RDF literals.
#'
#' Use rdf_literal() to explicitly serialize character values that
#' would otherwise be interpreted as resource identifiers or
#' previously serialized RDF terms.
#'
#' @param x A single, non-missing R scalar or RDF term.
#'
#' @return A character scalar containing a serialized RDF term.
#' @export
#'
#' @examples
#' rdf_term("Growth of Orange Trees")
#' rdf_term(42L)
#' rdf_term("https://example.org")
#' rdf_term(iri("urn:example:resource"))
#' rdf_term(blank_node("node1"))
#' rdf_term(rdf_literal("https://example.org"))
rdf_term <- function(x) {
  if (length(x) != 1L || !is.atomic(x) || anyNA(x)) {
    stop("rdf_term(): input must be a non-missing scalar value.")
  }

  # Explicit resource identifiers.
  if (inherits(x, "iri")) {
    return(sprintf("<%s>", as.character(x)))
  }

  if (inherits(x, "blank_node")) {
    return(paste0("_:", as.character(x)))
  }

  if (is.character(x)) {
    grammar <- rdf_grammar()

    # Preserve valid serialized RDF terms.
    pattern <- paste0("\\A", grammar$object, "\\z")

    if (grepl(pattern, x, perl = TRUE)) {
      return(x)
    }

    # Recognise HTTP and HTTPS resource identifiers.
    if (grepl("^https?://", x, ignore.case = TRUE)) {
      candidate <- sprintf("<%s>", x)
      pattern <- paste0("\\A", grammar$iri, "\\z")

      if (grepl(pattern, candidate, perl = TRUE)) {
        return(candidate)
      }
    }
  }

  # Delegate ordinary scalar values to the literal constructor.
  rdf_literal(x)
}
