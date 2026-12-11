##
## .zapi_get_library_endpoint()
##

test_that(".zapi_get_library_endpoint() returns the correct endpoint", {
  expect_equal(
    .zapi_get_library_endpoint("user"),
    "/users/"
  )

  expect_equal(
    .zapi_get_library_endpoint("group"),
    "/groups/"
  )
})

test_that(".zapi_get_library_endpoint() fails w/ invalid library types", {
  invalid_types <- list(
    NULL,
    "",
    NA_character_,
    "personal",
    "groups",
    "USER",
    "GROUP",
    123,
    TRUE,
    c("user", "group")
  )

  for (library_type in invalid_types) {
    expect_error(
      .zapi_get_library_endpoint(library_type),
      "'library_type' must be either 'user' or 'group'."
    )
  }
})

test_that(".zapi_get_library_endpoint() returns a single character string", {
  user_endpoint <- .zapi_get_library_endpoint("user")
  group_endpoint <- .zapi_get_library_endpoint("group")

  expect_type(user_endpoint, "character")
  expect_type(group_endpoint, "character")

  expect_length(user_endpoint, 1L)
  expect_length(group_endpoint, 1L)
})


##
## .zapi_build_query_params()
##

test_that(".zapi_build_query_params() returns default query parameters", {
  expect_identical(
    .zapi_build_query_params(),
    .ZOTERO_DEFAULT_QUERY_PARAMS
  )

  expect_identical(
    .zapi_build_query_params(list()),
    .ZOTERO_DEFAULT_QUERY_PARAMS
  )
})

test_that(".zapi_build_query_params() returns additional parameters", {
  query_params <- list(
    itemType = "journalArticle",
    tag = "systematic review"
  )

  result <- .zapi_build_query_params(query_params)

  expect_identical(
    result,
    c(
      .ZOTERO_DEFAULT_QUERY_PARAMS,
      query_params
    )
  )
})

test_that(".zapi_build_query_params() overrides default parameters", {
  query_params <- list(
    limit = 50,
    start = 100
  )

  result <- .zapi_build_query_params(query_params)

  expect_equal(result$limit, 50)
  expect_equal(result$start, 100)

  expect_equal(result$format, "json")
  expect_equal(result$include, "data")
})

test_that(".zapi_build_query_params() preserves query parameter names", {
  query_params <- list(
    itemType = "book",
    tag = "methodology"
  )

  result <- .zapi_build_query_params(query_params)

  expect_named(
    result,
    c(
      "format",
      "include",
      "limit",
      "start",
      "itemType",
      "tag"
    )
  )
})

test_that(".zapi_build_query_params() preserves original types", {
  query_params <- list(
    limit = 50L,
    includeTrashed = FALSE,
    itemType = "book"
  )

  result <- .zapi_build_query_params(query_params)

  expect_type(result$limit, "integer")
  expect_type(result$includeTrashed, "logical")
  expect_type(result$itemType, "character")
})

test_that(".zapi_build_query_params() fails w/ invalid query parameter type", {
  invalid_params <- list(
    "limit=100",
    100,
    TRUE,
    character(),
    c(limit = 100)
  )

  for (query_params in invalid_params) {
    expect_error(
      .zapi_build_query_params(query_params),
      "Argument 'query_params' must be a named list or NULL."
    )
  }
})

test_that(".zapi_build_query_params() fails w/ unnamed parameters", {
  expect_error(
    .zapi_build_query_params(
      list(100, itemType = "book")
    ),
    "unique, non-empty parameter names"
  )
})

test_that(".zapi_build_query_params() fails w/ empty parameter names", {
  query_params <- list(100)
  names(query_params) <- ""

  expect_error(
    .zapi_build_query_params(query_params),
    "unique, non-empty parameter names"
  )

  query_params <- list(100)
  names(query_params) <- NA_character_

  expect_error(
    .zapi_build_query_params(query_params),
    "unique, non-empty parameter names"
  )
})


test_that(".zapi_build_query_params() fails w/ duplicated parameter names", {
  query_params <- structure(
    list(100, 200),
    names = c("limit", "limit")
  )

  expect_error(
    .zapi_build_query_params(query_params),
    "unique, non-empty parameter names"
  )
})
