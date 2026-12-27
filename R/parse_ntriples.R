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
