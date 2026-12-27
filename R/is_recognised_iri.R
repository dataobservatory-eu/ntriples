#' Recognise conventional resource identifiers
#'
#' Recognise absolute IRIs belonging to a conservative set of
#' established URI schemes. Applies structural and RDF lexical
#' checks without normalising or resolving identifiers.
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

  # Conservative scheme-specific recognition patterns.
  web <- "^(https?|ftp)://[^/?#:@]+"
  urn <- "^urn:[A-Za-z0-9][A-Za-z0-9-]*:.+"
  mailto <- "^mailto:[^@/?#]+@[^@/?#]+"

  recognised <- grepl(
    paste(web, urn, mailto, sep = "|"),
    x,
    ignore.case = TRUE, perl = TRUE
  )

  # Reject characters incompatible with RDF IRI references.
  pattern <- paste0("\\A", rdf_grammar()$iri, "\\z")
  lexical <- grepl(pattern, paste0("<", x, ">"), perl = TRUE)

  !is.na(x) & recognised & lexical
}
