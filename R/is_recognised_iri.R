#' Recognise conventional resource identifiers
#'
#' Recognise absolute IRIs belonging to a conservative set of
#' established URI schemes without normalising or resolving them.
#'
#' @details
#' Recognises HTTP, HTTPS, FTP, URN and MAILTO identifiers using
#' scheme-specific structural checks and RDF lexical constraints.
#' Scheme recognition is case-insensitive.
#'
#' This is a recognition heuristic, not comprehensive URI validation.
#'
#' @param x A character vector.
#' @return A logical vector. Missing values return FALSE.
#' @keywords internal
#' @noRd
is_recognised_iri <- function(x) {
  if (!is.character(x)) {
    stop("is_recognised_iri(): x must be a character vector.")
  }

  host <- "(?:\\[[0-9A-Fa-f:.]+\\]|[^:/?#@\\[\\]]+)"
  web <- paste0(
    "^(?:https?|ftp)://(?:[^/?#@]+@)?",
    host, "(?::[0-9]+)?(?:[/?#].*)?$"
  )

  urn <- "^urn:[A-Za-z0-9][A-Za-z0-9-]{0,30}[A-Za-z0-9]:[^?#]+.*$"
  mailto <- "^mailto:[^@/?#]+@[^@/?#]+(?:\\?[^#]*)?$"

  recognised <- grepl(
    paste(web, urn, mailto, sep = "|"),
    x,
    ignore.case = TRUE, perl = TRUE
  )

  pattern <- paste0("\\A", rdf_grammar()$iri, "\\z")
  lexical <- grepl(pattern, paste0("<", x, ">"), perl = TRUE)

  raw <- !grepl("\\", x, fixed = TRUE) &
    !grepl("%(?![0-9A-Fa-f]{2})", x, perl = TRUE)

  !is.na(x) & recognised & lexical & raw
}
