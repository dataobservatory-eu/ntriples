#' RDF 1.1 lexical grammar
#'
#' Provides reusable regular expression patterns for RDF terms
#' in N-Triples and N-Quads syntax.
#'
#' @return A named list of regular expression patterns intended
#'   for use with Perl-compatible regular expressions.
#' @keywords internal
#' @noRd
rdf_grammar <- function() {
  # Escape sequences ------------------------------------------------------

  uchar <- "\\\\(?:u[0-9A-Fa-f]{4}|U[0-9A-Fa-f]{8})"
  echar <- "\\\\[tbnrf\"'\\\\]"

  # Resource identifiers --------------------------------------------------

  iri <- paste0(
    "<[A-Za-z][A-Za-z0-9+.-]*:",
    '(?:[^<>"{}|^`\\\\\\x00-\\x20]|',
    uchar, ")*>"
  )

  blank <- paste0(
    "_:[\\p{L}\\p{N}_]",
    "(?:[\\p{L}\\p{N}_.-]*[\\p{L}\\p{N}_-])?"
  )

  # Literals and qualifiers -----------------------------------------------

  literal <- paste0(
    '"(?:[^"\\\\\\r\\n]|',
    echar, "|", uchar, ')*"'
  )

  language <- "@[A-Za-z]+(?:-[A-Za-z0-9]+)*"

  literal_term <- paste0(
    literal, "(?:", language, "|\\^\\^", iri, ")?"
  )

  # Composite patterns ----------------------------------------------------

  resource <- paste0("(?:", iri, "|", blank, ")")
  object <- paste0("(?:", resource, "|", literal_term, ")")

  list(
    uchar = uchar,
    echar = echar,
    iri = iri,
    blank = blank,
    literal = literal,
    language = language,
    literal_term = literal_term,
    resource = resource,
    object = object
  )
}
