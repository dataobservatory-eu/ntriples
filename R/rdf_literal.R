#' Construct an RDF literal
#'
#' Serialise an R scalar as an RDF literal without interpreting
#' character values as IRIs or previously serialised RDF terms.
#' Use this function when the intended RDF term is a literal,
#' irrespective of the automatic recognition rules of [rdf_term()].
#'
#' @details
#' Unless a datatype or language tag is supplied, the RDF datatype
#' is inferred from the R value:
#'
#' | R type or class | RDF datatype |
#' |-----------------|--------------|
#' | character | xsd:string |
#' | integer | xsd:integer |
#' | double | xsd:double |
#' | logical | xsd:boolean |
#' | Date | xsd:date |
#' | POSIXct | xsd:dateTime |
#'
#' The `xsd` prefix denotes the XML Schema datatype namespace,
#' `http://www.w3.org/2001/XMLSchema#`.
#'
#' Character values are escaped for RDF serialisation. Resource
#' identifiers, blank node labels and previously serialised RDF
#' terms supplied as ordinary character values are treated as
#' literal content.
#'
#' An explicitly supplied datatype overrides the inferred datatype.
#' The datatype must be an absolute IRI. The function does not
#' establish whether the lexical value belongs to the value space
#' of the supplied datatype.
#'
#' Language tags can only be supplied for character values.
#' A datatype and a language tag cannot be supplied simultaneously.
#' Language tags are checked for their lexical structure, not
#' against a registry of language subtags.
#'
#' Infinite numeric values are represented using the XML Schema
#' lexical forms `INF` and `-INF`. Missing values, including `NaN`,
#' are not supported. Factors must be explicitly converted to
#' character labels or integer codes.
#'
#' @param x A single, non-missing supported R scalar.
#' @param datatype Optional absolute datatype IRI without angle brackets.
#' @param language Optional language tag without the leading `@`.
#' @return A character scalar containing a serialised RDF literal.
#' @seealso [rdf_term()], [iri()], [n_triple()], [n_quad()]
#' @references
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#'
#' W3C. [XML Schema Definition Language 1.1 Part 2: Datatypes](
#' https://www.w3.org/TR/xmlschema11-2/).
#' @export
#'
#' @examples
#' rdf_literal("Hello")
#' rdf_literal(42L)
#' rdf_literal(42.5)
#' rdf_literal(TRUE)
#' rdf_literal(Inf)
#' rdf_literal(-Inf)
#' rdf_literal(as.Date("2026-12-27"))
#' rdf_literal(as.POSIXct("2026-12-27 12:00:00", tz = "UTC"))
#'
#' # Language-tagged literals
#' rdf_literal("Lakóház", language = "hu")
#' rdf_literal("Dwelling", language = "en-GB")
#'
#' # Explicit datatype and lexical form
#' rdf_literal("0042",
#'   datatype = "http://www.w3.org/2001/XMLSchema#integer"
#' )
#'
#' # Preserve resource identifiers as literal content
#' rdf_literal("https://example.org")
#' rdf_literal("<urn:uuid:1234>")
#' rdf_literal("_:node1")
#' rdf_literal("a")
rdf_literal <- function(x, datatype = NULL, language = NULL) {
  if (length(x) != 1L || !is.atomic(x) || anyNA(x)) {
    stop("rdf_literal(): input must be a non-missing scalar.")
  }

  if (is.factor(x) || inherits(x, "iri") ||
    inherits(x, "blank_node")) {
    stop("rdf_literal(): explicitly convert input to character.")
  }

  if (!is.null(datatype) && !is.null(language)) {
    stop("rdf_literal(): datatype and language are mutually exclusive.")
  }

  xsd <- "http://www.w3.org/2001/XMLSchema#"

  # Determine lexical value and inferred datatype.
  if (inherits(x, "POSIXct")) {
    value <- format_xsd_datetime(x)
    inferred <- paste0(xsd, "dateTime")
  } else if (inherits(x, "Date")) {
    value <- as.character(x)
    inferred <- paste0(xsd, "date")
  } else if (is.integer(x)) {
    value <- as.character(x)
    inferred <- paste0(xsd, "integer")
  } else if (is.double(x)) {
    value <- if (is.infinite(x)) {
      if (x > 0) "INF" else "-INF"
    } else {
      as.character(x)
    }
    inferred <- paste0(xsd, "double")
  } else if (is.logical(x)) {
    value <- tolower(as.character(x))
    inferred <- paste0(xsd, "boolean")
  } else if (is.character(x)) {
    value <- x
    inferred <- paste0(xsd, "string")
  } else {
    stop("rdf_literal(): unsupported input type.")
  }

  lexical <- sprintf('"%s"', escape_literal(value))

  # Language-tagged literal.
  if (!is.null(language)) {
    if (!is.character(x)) {
      stop("rdf_literal(): language requires character input.")
    }

    pattern <- paste0("\\A", rdf_grammar()$language, "\\z")

    if (!is.character(language) || length(language) != 1L ||
      anyNA(language) ||
      !grepl(pattern, paste0("@", language), perl = TRUE)) {
      stop("rdf_literal(): invalid language tag.")
    }

    return(paste0(lexical, "@", language))
  }

  # Explicit or inferred datatype.
  if (is.null(datatype)) {
    datatype <- inferred
  }

  if (!is.character(datatype) || length(datatype) != 1L ||
    anyNA(datatype)) {
    stop("rdf_literal(): datatype must be a single IRI.")
  }

  datatype <- as.character(iri(datatype))

  sprintf("%s^^<%s>", lexical, datatype)
}
