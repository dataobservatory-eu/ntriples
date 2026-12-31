#' Construct Internationalised Resource Identifiers
#'
#' Perform lexical checks on absolute Internationalised Resource
#' Identifiers (IRIs) and assign the `iri` class.
#'
#' @param x A character vector of absolute IRIs without missing
#'   values or enclosing angle brackets.
#' @return A character vector with class `iri`.
#' @details
#' Unlike automatic recognition by [rdf_term()], explicit IRI
#' construction is not restricted to predefined URI schemes.
#' Identifiers are preserved without normalisation or resolution.
#'
#' See `vignette("resource-identification", package = "ntriples")`
#' for identifier construction and referential interoperability.
#' @seealso [rdf_term()], [rdf_literal()], [blank_node()],
#'   [expand_identifier()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#' @export
#' @examples
#' resource <- iri("https://example.org/resource")
#' resource
#' rdf_term(resource)
#'
#' # Construct identifiers with different schemes
#' iri(c("urn:example:resource", "custom:resource"))
#'
#' # Distinguish a resource identifier from literal content
#' rdf_term(resource)
#' rdf_literal(as.character(resource))
iri <- function(x) {
  if (!is.character(x) || anyNA(x)) {
    stop("iri(): x must be a character vector without missing values.")
  }

  # Require an absolute IRI scheme
  scheme <- "^[A-Za-z][A-Za-z0-9+.-]*:"

  # Characters forbidden in N-Triples IRI references
  forbidden <- '[<>"{}|^`\\\\[:space:][:cntrl:]]'

  if (!all(grepl(scheme, x))) {
    stop("iri(): invalid IRI: missing or invalid scheme.")
  }

  if (any(grepl(forbidden, x, perl = TRUE))) {
    stop("iri(): invalid IRI: contains forbidden characters.")
  }

  structure(x, class = c("iri", "character"))
}
