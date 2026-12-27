#' Construct an RDF statement
#'
#' Serialize RDF terms and validate their positions in a triple
#' or quad statement.
#'
#' @param s Subject IRI or blank node.
#' @param p Predicate IRI or rdf:type shorthand.
#' @param o Object RDF term or supported R scalar.
#' @param g Optional graph IRI or blank node.
#' @param caller Name of the calling function for error reporting.
#'
#' @return A character scalar containing an RDF statement.
#' @noRd
rdf_statement <- function(s, p, o, g = NULL, caller) {
  if (identical(p, "a")) {
    p <- iri("http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
  }

  s <- rdf_term(s)
  p <- rdf_term(p)
  o <- rdf_term(o)

  grammar <- rdf_grammar()

  resource <- paste0("\\A", grammar$resource, "\\z")
  predicate <- paste0("\\A", grammar$iri, "\\z")
  object <- paste0("\\A", grammar$object, "\\z")

  if (!grepl(resource, s, perl = TRUE)) {
    stop(caller, "(): subject must be an IRI or blank node.")
  }

  if (!grepl(predicate, p, perl = TRUE)) {
    stop(caller, "(): predicate must be an IRI.")
  }

  if (!grepl(object, o, perl = TRUE)) {
    stop(caller, "(): object must be a valid RDF term.")
  }

  if (is.null(g)) {
    return(sprintf("%s %s %s .", s, p, o))
  }

  g <- rdf_term(g)

  if (!grepl(resource, g, perl = TRUE)) {
    stop(caller, "(): graph must be an IRI or blank node.")
  }

  sprintf("%s %s %s %s .", s, p, o, g)
}
