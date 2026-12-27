#' Parse RDF statements
#'
#' Parse RDF 1.1 statements in N-Triples or N-Quads syntax into
#' a common tidy data frame. Statements with and without graph
#' names may occur in the same input.
#'
#' @details
#' Input may be supplied as a character vector containing
#' serialised RDF statements or as a path to a local RDF file.
#' Empty lines and comment lines are ignored.
#'
#' Each parsed statement occupies one row in the resulting
#' data frame. Input order and duplicate statements are preserved.
#'
#' IRI delimiters and literal quotation marks are removed.
#' RDF escape sequences are decoded into their corresponding
#' characters where representable in R. Blank node identifiers
#' retain their `"_:"` prefix.
#'
#' Literal values are returned as character strings rather than
#' coerced to R numeric, logical or temporal types. This preserves
#' lexical distinctions such as leading zeroes in typed literals.
#'
#' Plain string literals are assigned the datatype `xsd:string`.
#' Language-tagged literals are assigned the datatype
#' `rdf:langString`, with their language tag recorded separately.
#'
#' With `compact = TRUE`, entirely missing optional columns
#' are omitted. The optional columns are `o_datatype`,
#' `o_language`, `g` and `g_type`.
#'
#' With `compact = FALSE`, all nine columns are returned,
#' including for empty input.
#'
#' @section Representational limitations:
#' The parser preserves RDF term information rather than the
#' original textual presentation. Whitespace, comments, explicit
#' string datatype notation and the original choice of escape
#' sequences are not retained.
#'
#' R character strings cannot contain embedded NUL characters.
#' NUL characters are therefore represented using an escape
#' sequence, with a warning.
#'
#' The parser does not perform datatype value-space validation,
#' RDF entailment, graph canonicalisation or blank node
#' reconciliation across independently parsed documents.
#'
#' The implementation targets RDF 1.1. Extensions introduced in
#' RDF 1.2, currently under standardisation by the W3C, including
#' triple terms, are not yet supported.
#'
#' Turtle and TriG serialisation formats are outside the scope
#' of this parser.
#'
#' @param x A character vector of RDF statements or a path to
#'   a local N-Triples or N-Quads file.
#' @param compact Logical. Omit entirely missing optional columns.
#'   Defaults to `TRUE`.
#' @return A data frame with one row per RDF statement.
#'   The full representation contains nine character columns:
#'
#' | Column | Description |
#' |--------|-------------|
#' | s | Subject IRI or blank node identifier |
#' | p | Predicate IRI |
#' | o | Object IRI, blank node identifier or literal lexical value |
#' | s_type | Subject term type: `iri` or `blank` |
#' | o_type | Object term type: `iri`, `blank` or `literal` |
#' | o_datatype | Literal datatype IRI |
#' | o_language | Literal language tag |
#' | g | Graph IRI or blank node identifier |
#' | g_type | Graph term type: `iri` or `blank` |
#'
#' Inapplicable datatype, language and graph information is
#' represented by `NA_character_`. Both graph columns are
#' missing for default graph statements.
#'
#' @seealso [parse_ntriples()], [n_triple()], [n_triples()],
#'   [n_quad()], [n_quads()], [rdf_literal()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#'
#' W3C. [RDF 1.1 N-Quads](https://www.w3.org/TR/n-quads/).
#' @export
#'
#' @examples
#' s <- iri("urn:example:resource")
#' p <- iri("http://purl.org/dc/terms/title")
#' g <- iri("urn:example:graph")
#'
#' statements <- c(
#'   n_triple(s, p, "Example resource"),
#'   n_quad(s, p, rdf_literal("Példa", language = "hu"), g)
#' )
#'
#' parse_rdf_statements(statements)
#' parse_rdf_statements(statements, compact = FALSE)
#'
#' # Preserve the lexical form of a typed literal
#' literal <- rdf_literal("0042",
#'   datatype = "http://www.w3.org/2001/XMLSchema#integer"
#' )
#' parse_rdf_statements(n_triple(s, p, literal))
#'
#' # Preserve an IRI-like value as literal content
#' parse_rdf_statements(
#'   n_triple(s, p, rdf_literal("<urn:uuid:1234>"))
#' )
#'
#' # Inspect the full schema without statements
#' parse_rdf_statements(character(), compact = FALSE)
parse_rdf_statements <- function(x, compact = TRUE) {
  # Input validation and ingestion -------------------------------

  if (!is.character(x)) {
    stop("`x` must be a character vector of RDF statements ",
      "or a file path.",
      call. = FALSE
    )
  }

  if (anyNA(x)) {
    stop("`x` must not contain missing values.", call. = FALSE)
  }

  if (!is.logical(compact) || length(compact) != 1L ||
    is.na(compact)) {
    stop("`compact` must be TRUE or FALSE.", call. = FALSE)
  }

  if (length(x) == 1L && file.exists(x)) {
    bytes <- readBin(x, "raw", n = file.size(x))

    # Preserve raw NUL bytes as RDF Unicode escape sequences.
    if (any(bytes == as.raw(0))) {
      bytes <- do.call(c, lapply(bytes, function(b) {
        if (b == as.raw(0)) charToRaw("\\u0000") else b
      }))

      x <- strsplit(rawToChar(bytes), "\r\n|\n|\r")[[1L]]
      Encoding(x) <- "UTF-8"
    } else {
      x <- readLines(x, encoding = "UTF-8", warn = FALSE)
    }
  }

  # Input preparation --------------------------------------------

  x <- trimws(x)
  keep <- nzchar(x) & !startsWith(x, "#")
  lines <- which(keep)
  x <- x[keep]

  # Statement matching and syntax validation ---------------------

  grammar <- rdf_grammar()

  pattern <- paste0(
    "^(", grammar$resource, ")[ \t]*",
    "(", grammar$iri, ")[ \t]*",
    "(", grammar$object, ")[ \t]*",
    "(?:(", grammar$resource, ")[ \t]*)?",
    "\\.[ \t]*(?:#.*)?$"
  )

  matches <- regmatches(x, regexec(pattern, x, perl = TRUE))
  invalid <- lengths(matches) != 5L

  if (any(invalid)) {
    stop("Invalid RDF statements at line(s): ",
      paste(lines[invalid], collapse = ", "),
      call. = FALSE
    )
  }

  # RDF term extraction and classification -----------------------

  s <- vapply(matches, `[`, character(1), 2L)
  p <- vapply(matches, `[`, character(1), 3L)
  o <- vapply(matches, `[`, character(1), 4L)
  g <- vapply(matches, `[`, character(1), 5L)

  g[!nzchar(g)] <- NA_character_

  s_type <- ifelse(startsWith(s, "_:"), "blank", "iri")

  o_type <- ifelse(
    startsWith(o, '"'), "literal",
    ifelse(startsWith(o, "_:"), "blank", "iri")
  )

  g_type <- ifelse(
    is.na(g), NA_character_,
    ifelse(startsWith(g, "_:"), "blank", "iri")
  )

  # Literal datatypes and language tags --------------------------

  o_datatype <- rep(NA_character_, length(o))
  o_language <- rep(NA_character_, length(o))

  is_literal <- o_type == "literal"
  is_typed <- is_literal & grepl('"\\^\\^<.*>$', o)
  is_tagged <- is_literal & grepl('"@[A-Za-z0-9-]+$', o)

  o_datatype[is_literal] <-
    "http://www.w3.org/2001/XMLSchema#string"

  o_datatype[is_typed] <- sub(
    '^.*"\\^\\^<(.*)>$', "\\1", o[is_typed]
  )

  o_datatype[is_tagged] <-
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"

  o_language[is_tagged] <- sub('^.*"@', "", o[is_tagged])

  # Tabular representation ---------------------------------------

  out <- data.frame(
    s = sub("^<(.*)>$", "\\1", s),
    p = sub("^<(.*)>$", "\\1", p),
    o = sub("^<(.*)>$", "\\1", o),
    s_type = as.character(s_type),
    o_type = as.character(o_type),
    o_datatype = o_datatype,
    o_language = o_language,
    g = sub("^<(.*)>$", "\\1", g),
    g_type = as.character(g_type),
    stringsAsFactors = FALSE
  )

  # Separate literal values from qualifiers and quotation marks.
  out$o[is_literal] <- sub(
    paste0("^(", grammar$literal, ").*$"),
    "\\1", o[is_literal],
    perl = TRUE
  )

  out$o[is_literal] <- substring(
    out$o[is_literal], 2L, nchar(out$o[is_literal]) - 1L
  )

  # Decode escape sequences --------------------------------------

  out$s[out$s_type == "iri"] <-
    decode_rdf_escapes(out$s[out$s_type == "iri"])

  out$p <- decode_rdf_escapes(out$p)

  out$o[out$o_type != "blank"] <-
    decode_rdf_escapes(out$o[out$o_type != "blank"])

  out$o_datatype <- decode_rdf_escapes(out$o_datatype)

  graph_iri <- which(out$g_type == "iri")
  out$g[graph_iri] <- decode_rdf_escapes(out$g[graph_iri])

  # Compact representation ---------------------------------------

  if (compact) {
    optional <- c("o_datatype", "o_language", "g", "g_type")

    for (column in optional) {
      if (all(is.na(out[[column]]))) {
        out[[column]] <- NULL
      }
    }
  }

  out
}
