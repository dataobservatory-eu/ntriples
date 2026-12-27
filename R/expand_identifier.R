#' Expand established identifier prefixes
#'
#' Expand explicitly prefixed identifiers into absolute IRIs using
#' established namespace and resolver conventions. Unrecognised
#' identifiers and identifiers with unmatched structures are preserved.
#'
#' @param x A character vector of identifiers.
#'
#' @return A character vector of expanded identifiers.
#'   Missing values are preserved.
#' @export
#' @examples
#' expand_identifier(c(
#'   "doi:10.5281/zenodo.123456",
#'   "ark:/12345/abc",
#'   "wd:Q42",
#'   "wdt:P31",
#'   "Q42"
#' ))
expand_identifier <- function(x) {
  if (!is.character(x)) {
    stop("expand_identifier(): x must be a character vector.")
  }

  patterns <- c(
    "(?i)^doi:(10\\.[0-9]{4,}/\\S+)$",
    "^ark:(/[0-9]{5,}/\\S+)$",
    "^wd:([QP][1-9][0-9]*)$",
    "^wdt:(P[1-9][0-9]*)$",
    "^p:(P[1-9][0-9]*)$",
    "^ps:(P[1-9][0-9]*)$",
    "^pq:(P[1-9][0-9]*)$",
    "^pr:(P[1-9][0-9]*)$",
    "^wds:([QP][1-9][0-9]*-[A-Fa-f0-9-]+)$"
  )

  replacements <- c(
    "https://doi.org/\\1",
    "https://n2t.net/ark:\\1",
    "http://www.wikidata.org/entity/\\1",
    "http://www.wikidata.org/prop/direct/\\1",
    "http://www.wikidata.org/prop/\\1",
    "http://www.wikidata.org/prop/statement/\\1",
    "http://www.wikidata.org/prop/qualifier/\\1",
    "http://www.wikidata.org/prop/reference/\\1",
    "http://www.wikidata.org/entity/statement/\\1"
  )

  for (i in seq_along(patterns)) {
    x <- sub(patterns[i], replacements[i], x, perl = TRUE)
  }

  x
}
