#' Parse N-Triples statements
#'
#' Parse RDF 1.1 N-Triples statements into a tidy data frame.
#'
#' @param x A character vector of N-Triples statements or
#'   a path to a local N-Triples file.
#' @param compact Logical. Omit entirely missing optional columns.
#'   Defaults to `TRUE`.
#' @return A data frame with one row per RDF triple.
#'   The full representation contains seven character columns:
#'   `s`, `p`, `o`, `s_type`, `o_type`, `o_datatype` and
#'   `o_language`.
#' @details
#' This function uses [parse_rdf_statements()] internally,
#' rejects named graph statements and excludes graph columns.
#'
#' With `compact = TRUE`, entirely missing datatype and language
#' columns are omitted. Literal lexical values remain character
#' strings.
#'
#' See [parse_rdf_statements()] for column definitions, parsing
#' rules and representational limitations.
#' @seealso [parse_rdf_statements()], [n_triple()], [n_triples()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#' @export
#' @examples
#' s <- iri("urn:example:dwelling")
#' p <- "http://www.w3.org/2000/01/rdf-schema#label"
#'
#' statements <- c(
#'   n_triple(s, p, rdf_literal("Dwelling", language = "en")),
#'   n_triple(s, p, rdf_literal("Lakóház", language = "hu"))
#' )
#'
#' parse_ntriples(statements)
#'
#' # Compare compact and full representations
#' statement <- n_triple(s, "a", "urn:example:Building")
#' names(parse_ntriples(statement))
#' names(parse_ntriples(statement, compact = FALSE))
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
