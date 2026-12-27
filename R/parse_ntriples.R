#' Parse N-Triples statements
#'
#' Parse RDF 1.1 N-Triples statements into a tidy data frame
#' representing RDF triples.
#'
#' @details
#' This function uses [parse_rdf_statements()] internally
#' and restricts the accepted input to statements without
#' named graph identifiers.
#'
#' Input containing named graph statements is rejected.
#' Use [parse_rdf_statements()] when parsing N-Quads or
#' a mixture of default and named graph statements.
#'
#' The returned representation excludes the graph identifier
#' and graph term type columns of the general parser.
#'
#' With `compact = TRUE`, entirely missing datatype and
#' language columns are omitted. With `compact = FALSE`,
#' all seven columns are returned.
#'
#' Literal lexical values are preserved as character strings.
#' The same parsing rules and representational limitations
#' documented in [parse_rdf_statements()] apply.
#'
#' @param x A character vector of N-Triples statements or
#'   a path to a local N-Triples file.
#' @param compact Logical. Omit entirely missing optional columns.
#'   Defaults to `TRUE`.
#' @return A data frame with one row per RDF triple.
#'   The full representation contains seven character columns:
#'   `s`, `p`, `o`, `s_type`, `o_type`, `o_datatype` and
#'   `o_language`.
#' @seealso [parse_rdf_statements()], [n_triple()], [n_triples()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#' @export
#'
#' @examples
#' s <- iri("urn:example:resource")
#' p <- iri("http://purl.org/dc/terms/title")
#'
#' statements <- n_triples(c(
#'   n_triple(s, p, "Example resource"),
#'   n_triple(s, p, rdf_literal("Példa", language = "hu"))
#' ))
#'
#' parse_ntriples(statements)
#' parse_ntriples(statements, compact = FALSE)
#'
#' # Inspect the full schema without statements
#' parse_ntriples(character(), compact = FALSE)
parse_ntriples <- function(x, compact = TRUE) {
  out <- parse_rdf_statements(x, compact = compact)

  if ("g" %in% names(out) && any(!is.na(out$g))) {
    stop("Invalid N-Triples: named graphs are not permitted.",
      call. = FALSE
    )
  }

  out$g <- NULL
  out$g_type <- NULL
  out
}
