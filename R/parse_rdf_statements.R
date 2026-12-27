#' Parse RDF statements
#'
#' Parse RDF 1.1 statements in N-Triples or N-Quads syntax into
#' a common tidy data frame. Statements with and without graph
#' names may occur in the same input.
#'
#' @param x A character vector of RDF statements or a file path.
#' @param compact Logical. Omit entirely missing optional columns.
#'
#' @return A data.frame with one row per statement. Graph identifiers
#'   and graph term types are missing for default graph statements.
#' @seealso [n_triples()], [n_quads()]
#' @export
#'
#' @examples
#' s <- iri("urn:example:s")
#' p <- iri("urn:example:p")
#' g <- iri("urn:example:g")
#'
#' parse_rdf_statements(c(
#'   n_triple(s, p, "value"),
#'   n_quad(s, p, "value", g)
#' ))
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
