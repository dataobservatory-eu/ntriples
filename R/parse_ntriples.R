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
  # Input validation and ingestion -------------------------------

  if (!is.character(x)) {
    stop(
      "`x` must be a character vector of N-Triples statements ",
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
    # The decoder handles the representational warning.
    if (any(bytes == as.raw(0))) {
      bytes <- do.call(c, lapply(bytes, function(b) {
        if (b == as.raw(0)) charToRaw("\\u0000") else b
      }))

      x <- strsplit(rawToChar(bytes), "\r\n|\n|\r")[[1L]]
      Encoding(x) <- "UTF-8"
    } else {
      x <- readLines(x, encoding = "UTF-8")
    }
  }

  # Input preparation --------------------------------------------

  x <- trimws(x)

  # Ignore empty lines and standalone comments.
  keep <- nzchar(x) & !startsWith(x, "#")

  # Preserve original line numbers for error reporting.
  lines <- which(keep)
  x <- x[keep]

  # RDF 1.1 lexical grammar ---------------------------------------

  # Blank node identifiers
  blank <- "_:[\\p{L}\\p{N}_](?:[\\p{L}\\p{N}_.-]*[\\p{L}\\p{N}_-])?"

  # UCHAR: Unicode escape sequences
  uchar <- "\\\\(?:u[0-9A-Fa-f]{4}|U[0-9A-Fa-f]{8})"

  # ECHAR: permitted character escape sequences
  echar <- "\\\\[tbnrf\"'\\\\]"

  # Quoted literal, including permitted escape sequences
  literal <- paste0(
    '"(?:[^"\\\\\\r\\n]|',
    echar, "|", uchar, ')*"'
  )

  # IRIREF: require an absolute IRI with a scheme.
  iri <- paste0(
    "<[A-Za-z][A-Za-z0-9+.-]*:",
    '(?:[^<>"{}|^`\\\\\\x00-\\x20]|',
    uchar, ")*>"
  )

  # Language tag
  language <- "@[A-Za-z]+(?:-[A-Za-z0-9]+)*"

  # A resource is either an IRI or a blank node.
  resource <- paste0("(?:", iri, "|", blank, ")")

  # An object is a resource or a literal with an optional qualifier.
  object <- paste0(
    "(?:", resource, "|", literal,
    "(?:", language, "|\\^\\^", iri, ")?)"
  )

  # Statement matching and syntax validation ----------------------

  # Capture subject, predicate and object.
  # Permit minimal whitespace and trailing comments.
  pattern <- paste0(
    "^(", resource, ")[ \t]*",
    "(", iri, ")[ \t]*",
    "(", object, ")[ \t]*\\.[ \t]*(?:#.*)?$"
  )

  matches <- regmatches(
    x, regexec(pattern, x, perl = TRUE)
  )

  # Each match must contain the statement and three captured terms.
  invalid <- lengths(matches) != 4L

  if (any(invalid)) {
    stop(
      "Invalid N-Triples at line(s): ",
      paste(lines[invalid], collapse = ", "),
      call. = FALSE
    )
  }

  # RDF term extraction and classification -----------------------

  s <- vapply(matches, `[`, character(1), 2L)
  p <- vapply(matches, `[`, character(1), 3L)
  o <- vapply(matches, `[`, character(1), 4L)

  # Predicates are always IRIs.
  s_type <- ifelse(startsWith(s, "_:"), "blank", "iri")

  o_type <- ifelse(
    startsWith(o, '"'), "literal",
    ifelse(startsWith(o, "_:"), "blank", "iri")
  )

  # Literal datatypes and language tags ---------------------------

  # Qualifiers are inapplicable to non-literal objects.
  o_datatype <- rep(NA_character_, length(o))
  o_language <- rep(NA_character_, length(o))

  is_literal <- o_type == "literal"
  is_typed <- is_literal & grepl('"\\^\\^<.*>$', o)
  is_tagged <- is_literal & grepl('"@[A-Za-z0-9-]+$', o)

  # Default datatype of an unqualified literal
  o_datatype[is_literal] <-
    "http://www.w3.org/2001/XMLSchema#string"

  # Explicitly declared datatype
  o_datatype[is_typed] <- sub(
    '^.*"\\^\\^<(.*)>$', "\\1", o[is_typed]
  )

  # Language-tagged literals have an implicit RDF datatype.
  o_datatype[is_tagged] <-
    "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"

  o_language[is_tagged] <- sub(
    '^.*"@', "", o[is_tagged]
  )

  # Tabular representation ----------------------------------------

  # Remove IRI delimiters and retain blank node identifiers.
  out <- data.frame(
    s = sub("^<(.*)>$", "\\1", s),
    p = sub("^<(.*)>$", "\\1", p),
    o = sub("^<(.*)>$", "\\1", o),
    s_type = as.character(s_type),
    o_type = as.character(o_type),
    o_datatype = o_datatype,
    o_language = o_language,
    stringsAsFactors = FALSE
  )

  # Separate literal values from datatype and language qualifiers.
  out$o[is_literal] <- sub(
    paste0("^(", literal, ").*$"),
    "\\1", o[is_literal],
    perl = TRUE
  )

  # Remove enclosing quotation marks.
  out$o[is_literal] <- substring(
    out$o[is_literal], 2L,
    nchar(out$o[is_literal]) - 1L
  )

  # Decode escape sequences in subject IRIs.
  out$s[out$s_type == "iri"] <-
    decode_rdf_escapes(out$s[out$s_type == "iri"])

  # Predicates are always IRIs.
  out$p <- decode_rdf_escapes(out$p)

  # Decode literal values and object IRIs, but not blank nodes.
  out$o[out$o_type != "blank"] <-
    decode_rdf_escapes(out$o[out$o_type != "blank"])

  # Decode datatype IRIs, preserving missing values.
  out$o_datatype <- decode_rdf_escapes(out$o_datatype)

  # Compact representation ----------------------------------------

  # Omit qualifier columns that are entirely inapplicable.
  if (compact) {
    optional <- c("o_datatype", "o_language")

    for (column in optional) {
      if (all(is.na(out[[column]]))) {
        out[[column]] <- NULL
      }
    }
  }

  out
}
