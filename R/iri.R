#' Construct Internationalised Resource Identifiers
#'
#' Perform lexical checks on absolute Internationalised Resource
#' Identifiers (IRIs) and assign the `iri` class. Identifiers are
#' preserved exactly as supplied.
#'
#' @details
#' Explicit IRI construction requires an absolute identifier with
#' a valid scheme component and no prohibited characters.
#'
#' Unlike the automatic recognition performed by [rdf_term()],
#' this function is not restricted to a predefined set of URI
#' schemes. It allows the caller to explicitly identify a character
#' value as an RDF resource.
#'
#' Lexical validation does not establish that an identifier is
#' registered, resolvable, persistent or associated with an
#' existing resource. No network requests or normalisation
#' are performed.
#'
#' Supply identifiers without the angle brackets used in
#' N-Triples and N-Quads serialisation.
#'
#' @param x A character vector of absolute IRIs without missing values.
#' @return A character vector with class `iri`.
#' @seealso [rdf_term()], [rdf_literal()], [blank_node()],
#'   [expand_identifier()]
#' @references
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#'
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#' @export
#'
#' @examples
#' iri("https://example.org/resource")
#' iri("urn:example:resource")
#' iri("custom:resource")
#'
#' identifiers <- iri(c(
#'   "https://example.org/resource1",
#'   "https://example.org/resource2"
#' ))
#'
#' rdf_term(iri("custom:resource"))
#'
#' n_triple(
#'   iri("urn:example:subject"),
#'   "http://purl.org/dc/terms/title",
#'   "Example resource"
#' )
#' @references
#' W3C. [RDF 1.2 N-Triples](https://www.w3.org/TR/rdf12-n-triples/).
#' @export
iri <- function(x) {
  if (!is.character(x) || anyNA(x)) {
    stop("iri(): x must be a character vector without missing values.")
  }

  # Require an absolute IRI scheme
  scheme <- "^[A-Za-z][A-Za-z0-9+.-]*:"

  # Characters forbidden in N-Triples IRI references
  forbidden <- '[<>"{}|^`\\\\[:space:][:cntrl:]]'

  if (any(!grepl(scheme, x))) {
    stop("iri(): invalid IRI: missing or invalid scheme.")
  }

  if (any(grepl(forbidden, x, perl = TRUE))) {
    stop("iri(): invalid IRI: contains forbidden characters.")
  }

  structure(x, class = c("iri", "character"))
}
