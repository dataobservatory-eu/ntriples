#' Construct an RDF literal
#'
#' Serialise an R scalar as an RDF literal, without interpreting
#' character values as resource identifiers or serialised RDF terms.
#'
#' @param x A single, non-missing supported R scalar.
#' @param datatype Optional absolute datatype IRI without angle brackets.
#' @param language Optional language tag without the leading `@`.
#' @return A character scalar containing a serialised RDF literal.
#' @details
#' Unless specified explicitly, the datatype is inferred from `x`:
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
#' The `xsd` namespace is `http://www.w3.org/2001/XMLSchema#`.
#' Explicit datatypes override inference but do not trigger
#' datatype-specific lexical or value-space validation.
#'
#' Language tags require character input and cannot be combined
#' with an explicit datatype. Only their lexical structure is checked.
#'
#' Infinite values are supported as `INF` and `-INF`.
#' Missing values, including `NaN`, are not supported.
#' Factors, `iri` and `blank_node` objects require explicit conversion.
#'
#' See `vignette("rdf-terms", package = "ntriples")` for datatype
#' inference, lexical preservation and representational choices.
#' @seealso [rdf_term()], [iri()], [n_triple()], [n_quad()]
#' @references
#' W3C. [RDF 1.1 Concepts and Abstract Syntax](
#' https://www.w3.org/TR/rdf11-concepts/).
#'
#' W3C. [XML Schema Definition Language 1.1 Part 2: Datatypes](
#' https://www.w3.org/TR/xmlschema11-2/).
#' @export
#' @examples
#' # Native R types
#' rdf_literal(42L)
#' rdf_literal(42)
#' rdf_literal(TRUE)
#' rdf_literal(as.Date("2026-12-31"))
#'
#' # Language-tagged labels
#' rdf_literal("Dwelling", language = "en")
#' rdf_literal("Lakóház", language = "hu")
#'
#' # Preserve an explicit lexical form
#' xsd <- "http://www.w3.org/2001/XMLSchema#"
#' rdf_literal("0042", datatype = paste0(xsd, "integer"))
#'
#' # Preserve an identifier as literal content
#' rdf_literal("https://example.org")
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
