#' Parse RDF statements
#'
#' Parse RDF 1.1 N-Triples and N-Quads statements into a common
#' tidy data frame, preserving RDF term information and graph
#' membership.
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
#' | `s` | Subject IRI or blank node identifier |
#' | `p` | Predicate IRI |
#' | `o` | Object IRI, blank node identifier or literal lexical value |
#' | `s_type` | Subject term type: `iri` or `blank` |
#' | `o_type` | Object term type: `iri`, `blank` or `literal` |
#' | `o_datatype` | Literal datatype IRI |
#' | `o_language` | Literal language tag |
#' | `g` | Graph IRI or blank node identifier |
#' | `g_type` | Graph term type: `iri` or `blank` |
#'
#' Inapplicable datatype, language and graph information is
#' represented by `NA_character_`. Both graph columns contain
#' missing values for default graph statements.
#' @details
#' Empty lines and comments are ignored. Input order and
#' duplicate statements are preserved. Invalid statements
#' produce an error identifying the affected input lines.
#'
#' IRI delimiters and literal quotation marks are removed.
#' Escape sequences are decoded where representable in R.
#' Blank node identifiers retain their `"_:"` prefix.
#'
#' Literal lexical values remain character strings.
#' Plain strings receive the datatype `xsd:string` and
#' language-tagged literals receive `rdf:langString`.
#'
#' With `compact = TRUE`, entirely missing optional columns
#' (`o_datatype`, `o_language`, `g`, `g_type`) are omitted.
#' With `compact = FALSE`, all nine columns are returned,
#' including for empty input.
#'
#' See `vignette("rdf-statements", package = "ntriples")` for
#' parsing, transformation and round-trip examples.
#'
#' @section Representational limitations:
#' The parser preserves RDF term information, not the original
#' textual presentation, including whitespace, comments and
#' the choice of escape sequences or string datatype notation.
#'
#' Embedded NUL characters are represented using an escape
#' sequence, with a warning.
#'
#' Datatype value-space validation, RDF entailment, graph
#' canonicalisation and blank node reconciliation are outside
#' the scope of the parser.
#'
#' Turtle, TriG and RDF 1.2 extensions such as triple terms
#' are not supported.
#' @seealso [parse_ntriples()], [n_triple()], [n_triples()],
#'   [n_quad()], [n_quads()], [rdf_literal()]
#' @references
#' W3C. [RDF 1.1 N-Triples](https://www.w3.org/TR/n-triples/).
#'
#' W3C. [RDF 1.1 N-Quads](https://www.w3.org/TR/n-quads/).
#' @export
#' @examples
#' s <- iri("urn:example:orange:observation:1")
#' p <- "urn:example:orange:circumference"
#' g <- iri("urn:example:graph1")
#' xsd <- "http://www.w3.org/2001/XMLSchema#"
#'
#' # Preserve lexical distinctions and graph membership
#' statements <- c(
#'   n_triple(s, p, 30L),
#'   n_quad(s, p, rdf_literal("0030",
#'     datatype = paste0(xsd, "integer")
#'   ), g)
#' )
#'
#' parsed <- parse_rdf_statements(statements)
#' parsed[c("o", "o_datatype", "g")]
#'
#' # Explicit conversion to native R values
#' as.integer(parsed$o)
#'
#' # Select statements belonging to the default graph
#' parsed[is.na(parsed$g), ]
#'
#' # Inspect the full schema without statements
#' parse_rdf_statements(character(), compact = FALSE)
parse_rdf_statements <- function(x, compact = TRUE) {
  validate_parser_input(x, compact)
  x <- read_rdf_input(x)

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
      toString(lines[invalid]),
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

  # Classify object terms by their syntactic form.
  o_type <- rep("iri", length(o))
  o_type[startsWith(o, "_:")] <- "blank"
  o_type[startsWith(o, '"')] <- "literal"

  # Classify graph identifiers, preserving default graph membership as NA.
  g_type <- rep(NA_character_, length(g))
  g_type[!is.na(g)] <- "iri"
  g_type[!is.na(g) & startsWith(g, "_:")] <- "blank"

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


# Validate parser arguments.
#' @noRd
#' @keywords internal
validate_parser_input <- function(x, compact) {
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

  invisible(NULL)
}

# Read local RDF files, preserving embedded NUL bytes as escapes.
#' @noRd
#' @keywords internal
read_rdf_input <- function(x) {
  if (length(x) == 1L && file.exists(x)) {
    bytes <- readBin(x, "raw", n = file.size(x))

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

  x
}
