#' Construct an RDF literal
#'
#' Serialize an R scalar as an RDF literal without interpreting
#' character values as IRIs or previously serialized RDF terms.
#'
#' @param x A single, non-missing R scalar.
#' @param datatype Optional absolute datatype IRI.
#' @param language Optional language tag without the leading @.
#'
#' @return A character scalar containing a serialized RDF literal.
#' @export
#'
#' @examples
#' rdf_literal("Hello")
#' rdf_literal("a")
#' rdf_literal("Lakóház", language = "hu")
#' rdf_literal(42L)
#' rdf_literal(Inf)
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
