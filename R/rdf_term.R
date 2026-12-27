#' Convert an R scalar to an RDF term
#'
#' Serialise an R scalar as an RDF term, recognising explicit RDF
#' resources, previously serialised terms and conventional IRIs.
#'
#' @details
#' Conversion follows the following precedence:
#'
#' 1. Objects constructed with [iri()] or [blank_node()] are
#'    serialised as RDF resources.
#' 2. Character values matching the RDF term grammar are preserved.
#' 3. HTTP, HTTPS, FTP, URN and MAILTO identifiers are automatically
#'    recognised using conservative structural and lexical checks.
#' 4. Remaining values are serialised using [rdf_literal()].
#'
#' Automatic IRI recognition is case-insensitive with respect to the
#' scheme. Identifiers are neither normalised nor resolved.
#' Recognition does not establish that a resource exists.
#'
#' Other absolute IRI schemes can be supplied explicitly using [iri()].
#' Use [expand_identifier()] to expand supported identifier prefixes
#' before serialisation.
#'
#' Use [rdf_literal()] to preserve character values that would
#' otherwise be interpreted as resources or serialised RDF terms.
#'
#' The Turtle shorthand `a` is interpreted as `rdf:type` only in
#' the predicate position of [n_triple()] and [n_quad()].
#'
#' @param x A single, non-missing R scalar or RDF term.
#' @return A character scalar containing a serialised RDF term.
#' @seealso [iri()], [blank_node()], [rdf_literal()],
#'   [expand_identifier()], [n_triple()], [n_quad()]
#' @export
#'
#' @examples
#' rdf_term("Growth of Orange Trees")
#' rdf_term(42L)
#' rdf_term("https://example.org")
#' rdf_term("ftp://example.org/file")
#' rdf_term("mailto:info@example.org")
#' rdf_term("urn:isbn:9780140449136")
#'
#' # Explicit resource construction
#' rdf_term(iri("custom:resource"))
#' rdf_term(blank_node("node1"))
#'
#' # Explicit identifier expansion
#' rdf_term(expand_identifier("wd:Q42"))
#' rdf_term(expand_identifier("doi:10.5281/zenodo.123456"))
#'
#' # Explicit literal construction
#' rdf_term(rdf_literal("https://example.org"))
#' rdf_term(rdf_literal("<urn:uuid:1234>"))
#'
#' # Ambiguous character values remain literals
#' rdf_term("a")
#' rdf_term("Q42")
#' rdf_term("C:/documents")
rdf_term <- function(x) {
  if (length(x) != 1L || !is.atomic(x) || anyNA(x)) {
    stop("rdf_term(): input must be a non-missing scalar value.")
  }

  if (inherits(x, "iri")) {
    return(sprintf("<%s>", as.character(x)))
  }

  if (inherits(x, "blank_node")) {
    return(paste0("_:", as.character(x)))
  }

  if (is.character(x)) {
    pattern <- paste0("\\A", rdf_grammar()$object, "\\z")

    if (grepl(pattern, x, perl = TRUE)) {
      return(x)
    }
    if (is_recognised_iri(x)) {
      return(sprintf("<%s>", x))
    }
  }

  rdf_literal(x)
}
