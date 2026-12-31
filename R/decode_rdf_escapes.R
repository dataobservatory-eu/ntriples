#' Decode RDF escape sequences
#'
#' Decode character (ECHAR) and Unicode (UCHAR) escape sequences
#' according to RDF 1.1. Escapes are decoded in a single pass
#' to prevent recursive interpretation of escaped backslashes.
#'
#' @param x A character vector containing RDF lexical forms
#'   or IRI strings without enclosing delimiters.
#'
#' @return A character vector of the same length as `x`,
#'   with escape sequences decoded and missing values preserved.
#'
#' @details
#' Invalid Unicode code points produce an error.
#' U+0000 is retained as an escape sequence with a warning
#' because R character strings cannot represent embedded NUL
#' characters.
#'
#' @noRd

decode_rdf_escapes <- function(x) {
  missing <- is.na(x)

  # RDF character escapes ----------------------------------------

  echar <- c(
    "t" = "\t",
    "b" = "\b",
    "n" = "\n",
    "r" = "\r",
    "f" = "\f",
    '"' = '"',
    "'" = "'",
    "\\" = "\\"
  )

  pattern <- paste0(
    "\\\\(?:u[0-9A-Fa-f]{4}|",
    "U[0-9A-Fa-f]{8}|[tbnrf\"'\\\\])"
  )

  # Locate escape sequences --------------------------------------

  positions <- gregexpr(pattern, x, perl = TRUE)
  escapes <- regmatches(x, positions)

  # Decode matched sequences -------------------------------------

  decoded <- lapply(escapes, function(tokens) {
    vapply(tokens, function(token) {
      kind <- substr(token, 2L, 2L)

      # Ordinary character escape
      if (kind %in% names(echar)) {
        return(unname(echar[kind]))
      }

      # Unicode escape
      point <- strtoi(substring(token, 3L), base = 16L)

      if (is.na(point) || point > 0x10FFFF ||
            (point >= 0xD800 && point <= 0xDFFF)) {
        stop("Invalid Unicode code point: ", token,
          call. = FALSE
        )
      }

      # R cannot represent U+0000 directly.
      if (point == 0L) {
        warning("NUL character preserved as \\u0000",
          call. = FALSE
        )
        return("\\u0000")
      }

      intToUtf8(point)
    }, character(1), USE.NAMES = FALSE)
  })

  # Replace escapes in a single pass -----------------------------

  regmatches(x, positions) <- decoded

  # Preserve missing values as NA rather than literal "NA".
  x[missing] <- NA_character_

  x
}
