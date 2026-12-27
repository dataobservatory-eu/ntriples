#' Parse N-Triples statements
#'
#' Parse RDF 1.1 N-Triples into a tidy data frame.
#'
#' @param x A character vector of N-Triples statements
#'   or a path to an N-Triples file.
#' @param compact Logical. Omit entirely missing optional columns.
#'
#' @return A data.frame with one row per statement.
#' @export
parse_ntriples <- function(x, compact = TRUE) {
  parse_rdf_statements(x, compact = compact, quads = FALSE)
}
