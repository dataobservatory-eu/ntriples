#' Describe a person in RDF
#'
#' Serialise a `utils::person` object as RDF statements
#' using PROV-O or FOAF.
#'
#' @param x A single `utils::person` object.
#' @param ontology Ontology to use: `"prov"` (default) or `"foaf"`.
#' @param subject Optional IRI or blank node identifier for the person.
#'   Overrides any authority identifier found in `x`.
#' @return A character vector of N-Triples statements describing
#'   the agent's type and, when available, name.
#' @details
#' An ORCID, ISNI, VIAF or Wikidata identifier is used when
#' available in the person object. Otherwise, `subject`
#' must be supplied explicitly.
#'
#' | Ontology | Agent type | Name predicate |
#' |----------|------------|----------------|
#' | `prov` | `prov:Agent` | `rdfs:label` |
#' | `foaf` | `foaf:Person` | `foaf:name` |
#'
#' Authority identifiers are not externally verified.
#' Person roles are ignored: describing an agent is distinct
#' from describing its participation in an activity.
#'
#' See `vignette("statistical-computing", package = "ntriples")`
#' for examples of authorship and provenance.
#' @seealso [utils::person()], [iri()], [blank_node()], [n_triples()]
#' @references
#' W3C. [PROV-O: The PROV Ontology](https://www.w3.org/TR/prov-o/).
#'
#' [FOAF Vocabulary Specification](http://xmlns.com/foaf/spec/).
#' @export
#' @examples
#' author <- utils::person(
#'   given = "Daniel", family = "Antal",
#'   comment = c(ORCID = "0000-0001-7513-6760")
#' )
#'
#' # Describe the same person using different vocabularies
#' person_triples(author)
#' person_triples(author, ontology = "foaf")
#'
#' # Describe a person without an authority identifier
#' contributor <- utils::person(given = "Jane", family = "Doe")
#' person_triples(contributor, subject = "_:jane")
#'
#' # Override the authority identifier
#' person_triples(author, subject = "urn:example:author")
person_triples <- function(
  x,
  ontology = c("prov", "foaf"),
  subject = NULL
) {
  ontology <- match.arg(ontology)

  if (!inherits(x, "person") || length(x) != 1) {
    stop("person_triples(): x must be a single utils::person object.")
  }

  # Resolve the person's identifier
  if (is.null(subject)) {
    subject <- get_person_iri(x)
  }

  if (is.null(subject)) {
    stop("person_triples(): subject is required without an authority IRI.")
  }

  # Subjects must be absolute IRIs or valid blank-node identifiers
  if (!is.character(subject) || length(subject) != 1 || is.na(subject)) {
    stop("person_triples(): subject must be an IRI or blank node.")
  }

  if (!grepl("^_:[A-Za-z][A-Za-z0-9._-]*$", subject)) {
    subject <- iri(as.character(subject))
  }

  # Ontology-specific terms
  vocabularies <- list(
    prov = list(
      type = "http://www.w3.org/ns/prov#Agent",
      name = "http://www.w3.org/2000/01/rdf-schema#label"
    ),
    foaf = list(
      type = "http://xmlns.com/foaf/0.1/Person",
      name = "http://xmlns.com/foaf/0.1/name"
    )
  )

  vocab <- vocabularies[[ontology]]

  # Agent type is always present
  triples <- n_triple(subject, "a", vocab$type)

  # Add a name only when available
  name_parts <- c(x$given, x$family)
  name_parts <- name_parts[!is.na(name_parts) & nzchar(trimws(name_parts))]
  name <- trimws(paste(name_parts, collapse = " "))

  if (nzchar(name)) {
    triples <- c(triples, n_triple(subject, vocab$name, name))
  }

  n_triples(triples)
}
