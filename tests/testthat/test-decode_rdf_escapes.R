test_that("RDF character escapes are decoded", {
  expect_identical(decode_rdf_escapes("a\\tb"), "a\tb")
  expect_identical(decode_rdf_escapes("a\\nb"), "a\nb")
  expect_identical(decode_rdf_escapes('a\\"b'), 'a"b')
})

test_that("RDF Unicode escapes are decoded", {
  expect_identical(decode_rdf_escapes("\\u0041"), "A")
  expect_identical(decode_rdf_escapes("\\U00000041"), "A")
  expect_identical(decode_rdf_escapes("\\u00E1"), "\u00E1")
})

test_that("Escapes are not decoded recursively", {
  expect_identical(
    decode_rdf_escapes("\\\\u0041"),
    "\\u0041"
  )
})

test_that("Invalid Unicode code points are rejected", {
  expect_error(decode_rdf_escapes("\\uD800"))
  expect_error(decode_rdf_escapes("\\U00110000"))
})

test_that("Vector structure is preserved", {
  expect_identical(
    decode_rdf_escapes(c("\\u0041", "B", NA_character_)),
    c("A", "B", NA_character_)
  )
  expect_identical(
    decode_rdf_escapes(character()),
    character()
  )
})
