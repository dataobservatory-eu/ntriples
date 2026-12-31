#' Convert an R scalar to an RDF term
#'
#' Serialise an R scalar, recognising explicit RDF resources,
#' previously serialised RDF terms and conventional IRIs.
#'
#' @param x A single, non-missing R scalar or RDF term.
#' @return A character scalar containing a serialised RDF term.
#' @details
#' Conversion follows this precedence:
#'
#' 1. Explicit resources constructed with [iri()] or [blank_node()].
#' 2. Character values matching the RDF term grammar.
#' 3. Conventional HTTP, HTTPS, FTP, URN and MAILTO identifiers.
#' 4. Remaining supported values, converted using [rdf_literal()].
#'
#' Automatic IRI recognition is case-insensitive for schemes.
#' Identifiers are neither normalised nor resolved.
#' Other schemes require explicit construction with [iri()].
#'
#' Use [expand_identifier()] for supported identifier prefixes
#' and [rdf_literal()] to prevent automatic resource recognition.
#'
#' The shorthand `a` represents `rdf:type` only in the predicate
#' position of [n_triple()] and [n_quad()].
#'
#' See `vignette("rdf-terms", package = "ntriples")` for
#' recognition rules and explicit term construction.
#' @seealso [iri()], [blank_node()], [rdf_literal()],
#'   [expand_identifier()], [n_triple()], [n_quad()]
#' @export
#' @examples
#' rdf_term("Growth of Orange Trees")
#' rdf_term(42L)
#'
#' # Automatic recognition versus explicit literal construction
#' identifier <- "https://example.org"
#' rdf_term(identifier)
#' rdf_term(rdf_literal(identifier))
#'
#' # Explicit resource construction
#' rdf_term(iri("custom:resource"))
#' rdf_term(blank_node("node1"))
#'
#' # Unqualified versus expanded identifiers
#' rdf_term("Q42")
#' rdf_term(expand_identifier("wd:Q42"))
#'
#' # Preserve an already serialised RDF term
#' rdf_term('"Dwelling"@en')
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
    return(serialise_character_term(x))
  }

  rdf_literal(x)
}

# Interpret character input as an RDF term or literal.
#' @noRd
#' @keywords internal
serialise_character_term <- function(x) {
  pattern <- paste0("\\A", rdf_grammar()$object, "\\z")

  if (grepl(pattern, x, perl = TRUE)) {
    return(x)
  }

  if (is_recognised_iri(x)) {
    return(sprintf("<%s>", x))
  }

  rdf_literal(x)
}
