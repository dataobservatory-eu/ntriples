test_that("Blank node identifiers retain their semantic class", {
  x <- blank_node("node1")

  expect_s3_class(x, "blank_node")
  expect_type(x, "character")
  expect_identical(as.character(x), "node1")
})

test_that("Blank node construction is vectorised", {
  values <- c("node1", "node-2", "node.3", "123", "árvíz")
  x <- blank_node(values)

  expect_s3_class(x, "blank_node")
  expect_identical(as.character(x), values)
  expect_length(x, length(values))
})

test_that("Invalid blank node identifiers are rejected", {
  expect_error(blank_node(""), "invalid blank node")
  expect_error(blank_node("_:node1"), "invalid blank node")
  expect_error(blank_node("node."), "invalid blank node")
  expect_error(blank_node("node 1"), "invalid blank node")
  expect_error(blank_node("-node"), "invalid blank node")
  expect_error(blank_node(c("valid", "not valid")), "invalid blank node")
})

test_that("Invalid input types and missing values are rejected", {
  expect_error(blank_node(42L), "character vector")
  expect_error(blank_node(list("node1")), "character vector")
  expect_error(blank_node(NA_character_), "character vector")
  expect_error(blank_node(c("node1", NA)), "character vector")
})

test_that("Empty character vectors are supported", {
  x <- blank_node(character())

  expect_s3_class(x, "blank_node")
  expect_length(x, 0L)
})
