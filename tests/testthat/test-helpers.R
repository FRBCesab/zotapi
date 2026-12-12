##
## .zapi_build_collection_paths()
##

test_that(".zapi_build_collection_paths() builds paths for top-level coll.", {
  collections <- data.frame(
    collection_key = c("AAAA1111", "BBBB2222"),
    collection_name = c("Ecology", "Climate change"),
    parent_collection_key = c(NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_path,
    c("Climate change", "Ecology")
  )
})

test_that(".zapi_build_collection_paths() builds paths for nested coll.", {
  collections <- data.frame(
    collection_key = c("AAAA1111", "BBBB2222"),
    collection_name = c("Ecology", "Field studies"),
    parent_collection_key = c(NA_character_, "AAAA1111"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_path,
    c("Ecology", "Ecology/Field studies")
  )

  collections <- data.frame(
    collection_key = c("AAAA1111", "BBBB2222", "CCCC3333"),
    collection_name = c("Ecology", "Field studies", "Sampling"),
    parent_collection_key = c(NA_character_, "AAAA1111", "BBBB2222"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_path,
    c(
      "Ecology",
      "Ecology/Field studies",
      "Ecology/Field studies/Sampling"
    )
  )
})

test_that(".zapi_build_collection_paths() handles children before parents", {
  collections <- data.frame(
    collection_key = c("CCCC3333", "AAAA1111", "BBBB2222"),
    collection_name = c("Sampling", "Ecology", "Field studies"),
    parent_collection_key = c("BBBB2222", NA_character_, "AAAA1111"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_path,
    c(
      "Ecology",
      "Ecology/Field studies",
      "Ecology/Field studies/Sampling"
    )
  )
})

test_that(".zapi_build_collection_paths() handles independent coll. trees", {
  collections <- data.frame(
    collection_key = c("AAAA1111", "BBBB2222", "CCCC3333", "DDDD4444"),
    collection_name = c(
      "Ecology",
      "Field studies",
      "Climate change",
      "Reports"
    ),
    parent_collection_key = c(
      NA_character_,
      "AAAA1111",
      NA_character_,
      "CCCC3333"
    ),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_path,
    c(
      "Climate change",
      "Climate change/Reports",
      "Ecology",
      "Ecology/Field studies"
    )
  )
})

test_that(".zapi_build_collection_paths() uses separator without spaces", {
  collections <- data.frame(
    collection_key = c("AAAA1111", "BBBB2222", "CCCC3333"),
    collection_name = c("My library", "Field work", "Sampling"),
    parent_collection_key = c(NA_character_, "AAAA1111", "BBBB2222"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_path,
    c(
      "My library",
      "My library/Field work",
      "My library/Field work/Sampling"
    )
  )
})

test_that(".zapi_build_collection_paths() preserves input order", {
  collections <- data.frame(
    collection_key = c("CCCC3333", "AAAA1111", "BBBB2222"),
    collection_name = c("Sampling", "Ecology", "Field studies"),
    parent_collection_key = c("BBBB2222", NA_character_, "AAAA1111"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result$collection_key,
    sort(collections$collection_key)
  )
})

test_that(".zapi_build_collection_paths() handles empty collections", {
  collections <- data.frame(
    collection_name = character(),
    collection_key = character(),
    parent_collection_key = character(),
    stringsAsFactors = FALSE
  )

  result <- .zapi_build_collection_paths(collections)

  expect_identical(
    result,
    collections |>
      transform(collection_path = character())
  )
})

test_that(".zapi_build_collection_paths() rejects missing parent collections", {
  collections <- data.frame(
    collection_name = "Field studies",
    collection_key = "AAAA1111",
    parent_collection_key = "BBBB2222",
    stringsAsFactors = FALSE
  )

  expect_error(
    .zapi_build_collection_paths(collections),
    "Parent collection not found in collection hierarchy."
  )
})

test_that(".zapi_build_collection_paths() rejects circular references", {
  collections <- data.frame(
    collection_name = c("Ecology", "Field studies"),
    collection_key = c("AAAA1111", "BBBB2222"),
    parent_collection_key = c("BBBB2222", "AAAA1111"),
    stringsAsFactors = FALSE
  )

  expect_error(
    .zapi_build_collection_paths(collections),
    "Circular reference"
  )
})

test_that(".zapi_build_collection_paths() rejects self-referencing coll.", {
  collections <- data.frame(
    collection_name = "Ecology",
    collection_key = "AAAA1111",
    parent_collection_key = "AAAA1111",
    stringsAsFactors = FALSE
  )

  expect_error(
    .zapi_build_collection_paths(collections),
    "Circular reference"
  )
})
