test_that("Conventional resource identifiers are recognised", {
  x <- c(
    "http://example.org",
    "https://example.org/resource",
    "HTTPS://example.org",
    "http://localhost:8080/resource",
    "ftp://example.org/file",
    "mailto:info@example.org",
    "mailto:info@example.org?subject=Hello",
    "urn:isbn:9780140449136",
    "urn:uuid:1234",
    "https://példa.hu/árvíz"
  )

  expect_true(all(is_recognised_iri(x)))
})

test_that("Ambiguous identifiers are not automatically recognised", {
  x <- c(
    "a", "Q42", "wd:Q42", "Note:important",
    "C:/documents/file.txt", "D:\\documents",
    "example.org", "info@example.org",
    "doi:10.1234/example", "ark:/12345/abc",
    "file:///home/user/document.txt"
  )

  expect_false(any(is_recognised_iri(x)))
})

test_that("Incomplete and lexically invalid IRIs are not recognised", {
  x <- c(
    "https://", "ftp://", "https:///path",
    "urn:", "urn:uuid:", "mailto:",
    "mailto:example.org",
    "https://example.org/a b",
    "https://example.org/<resource>",
    "https://example.org/a|b"
  )

  expect_false(any(is_recognised_iri(x)))
})

test_that("IRI recognition is vectorised and handles missing values", {
  expect_identical(
    is_recognised_iri(c("https://example.org", "text", NA_character_)),
    c(TRUE, FALSE, FALSE)
  )

  expect_identical(is_recognised_iri(""), FALSE)
  expect_identical(is_recognised_iri(character()), logical())
  expect_error(is_recognised_iri(42L), "character vector")
})


test_that("Network authorities and encoded identifiers are recognised", {
  x <- c(
    "http://127.0.0.1:8080/resource",
    "http://[::1]:8080/resource",
    "https://[2001:db8::1]/resource",
    "ftp://user@example.org/file",
    "https://example.org/a%20b",
    "https://example.org?x=1#section",
    "mailto:info@example.org?subject=Hello%20world",
    "URN:ISBN:9780140449136"
  )

  expect_true(all(is_recognised_iri(x)))
})

test_that("Malformed authorities and identifier components are rejected", {
  x <- c(
    "https://:8080",
    "https://example.org:abc",
    "https://example.org:",
    "https://[::1",
    "https://@",
    "https://example.org/a%ZZ",
    "https://example.org/a%",
    "https://example.org/\\u0041",
    "urn:x:value",
    "urn:-example:value",
    "urn:example-:value",
    "urn:example:?query",
    "mailto:@example.org",
    "mailto:user@",
    "mailto:user@example.org@other.org"
  )

  expect_false(any(is_recognised_iri(x)))
})
