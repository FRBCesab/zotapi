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
  invalid_scopes <- list(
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

  for (scope in invalid_scopes) {
    expect_error(
      .zapi_get_library_endpoint(scope),
      "Argument 'scope' must be either 'user' or 'group'."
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


##
## .zapi_build_request_url()
##

test_that(".zapi_build_request_url() builds user library request URL", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "items"
  )

  expect_type(url, "character")
  expect_length(url, 1L)

  expect_match(
    url,
    "^https://api\\.zotero\\.org/users/123456/items\\?"
  )
})

test_that(".zapi_build_request_url() builds group library request URL", {
  url <- .zapi_build_request_url(
    scope = "group",
    identifier = "987654",
    endpoint = "items"
  )

  expect_match(
    url,
    "^https://api\\.zotero\\.org/groups/987654/items\\?"
  )
})

test_that(".zapi_build_request_url() includes default query parameters", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "items"
  )

  expect_match(url, "format=json")
  expect_match(url, "include=data")
  expect_match(url, "limit=100")
  expect_match(url, "start=0")
})

test_that(".zapi_build_request_url() includes additional query parameters", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "items",
    query_params = list(
      itemType = "journalArticle",
      tag = "methodology"
    )
  )

  expect_match(url, "itemType=journalArticle")
  expect_match(url, "tag=methodology")
})

test_that(".zapi_build_request_url() overrides default parameters", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "items",
    query_params = list(
      limit = 50,
      start = 100
    )
  )

  expect_match(url, "limit=50")
  expect_match(url, "start=100")

  expect_false(grepl("limit=100", url, fixed = TRUE))
  expect_false(grepl("start=0", url, fixed = TRUE))
})

test_that(".zapi_build_request_url() encodes special characters", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "items",
    query_params = list(
      tag = "systematic review & methodology"
    )
  )

  expect_match(url, "%26")
})

test_that(".zapi_build_request_url() normalizes endpoint paths", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "/items/"
  )

  expect_match(
    url,
    "^https://api\\.zotero\\.org/users/123456/items\\?"
  )
})

test_that(".zapi_build_request_url() supports nested endpoints", {
  url <- .zapi_build_request_url(
    scope = "user",
    identifier = "123456",
    endpoint = "items/ABCD1234"
  )

  expect_match(
    url,
    "^https://api\\.zotero\\.org/users/123456/items/ABCD1234\\?"
  )
})

test_that(".zapi_build_request_url() fails w/ invalid library types", {
  expect_error(
    .zapi_build_request_url(
      scope = "personal",
      identifier = "123456",
      endpoint = "items"
    ),
    "Argument 'scope' must be either 'user' or 'group'."
  )
})


test_that(".zapi_build_request_url() fails w/ invalid library identifiers", {
  invalid_ids <- list(
    NULL,
    "",
    " ",
    NA_character_,
    123456,
    c("123456", "654321"),
    "123/456",
    "123?456",
    "123#456"
  )

  for (identifier in invalid_ids) {
    expect_error(
      .zapi_build_request_url(
        scope = "user",
        identifier = identifier,
        endpoint = "items"
      ),
      paste(
        "Argument 'identifier' must be a non-empty character string",
        "without URL separators."
      )
    )
  }
})

test_that(".zapi_build_request_url() fails w/ invalid endpoints", {
  invalid_endpoints <- list(
    NULL,
    "",
    " ",
    NA_character_,
    123,
    c("items", "collections"),
    "?format=json",
    "items#fragment"
  )

  for (endpoint in invalid_endpoints) {
    expect_error(
      .zapi_build_request_url(
        scope = "user",
        identifier = "123456",
        endpoint = endpoint
      ),
      paste(
        "Argument 'endpoint' must be a non-empty character string",
        "without query or fragment components."
      )
    )
  }
})

test_that(".zapi_build_request_url() fails w/ empty normalized endpoints", {
  expect_error(
    .zapi_build_request_url(
      scope = "user",
      identifier = "123456",
      endpoint = "///"
    ),
    "Argument 'endpoint' must specify a valid API endpoint."
  )
})


test_that(".zapi_build_request_url() fails w/ invalid query parameters", {
  expect_error(
    .zapi_build_request_url(
      scope = "user",
      identifier = "123456",
      endpoint = "items",
      query_params = "limit=100"
    ),
    "Argument 'query_params' must be a named list or NULL."
  )
})


##
## .zapi_perform_request()
##

test_that(".zapi_perform_request() validates url", {
  invalid_urls <- list(
    NULL,
    NA_character_,
    "",
    character(),
    c("https://api.zotero.org", "https://example.com"),
    123,
    TRUE
  )

  for (url in invalid_urls) {
    expect_error(
      .zapi_perform_request(url = url),
      "Argument 'url' must be a non-empty character string."
    )
  }
})

test_that(".zapi_perform_request() validates timeout", {
  invalid_timeouts <- list(
    NULL,
    NA_real_,
    0,
    -1,
    Inf,
    -Inf,
    NaN,
    character(),
    "30",
    TRUE,
    c(10, 20)
  )

  for (timeout in invalid_timeouts) {
    expect_error(
      .zapi_perform_request(
        url = "https://api.zotero.org/users/6788942/collections",
        timeout = timeout
      ),
      "Argument 'timeout' must be a positive finite number."
    )
  }
})

test_that(".zapi_perform_request() returns a successful HTTP response", {
  vcr::use_cassette("zapi_perform_request-success", {
    url <- .zapi_build_request_url(
      scope = "user",
      identifier = Sys.getenv("ZOTERO_USER_ID"),
      endpoint = "collections"
    )

    response <- .zapi_perform_request(url = url)

    expect_s3_class(response, "httr2_response")

    expect_equal(
      httr2::resp_status(response),
      200L
    )
  })
})

test_that(".zapi_perform_request() handles HTTP 404", {
  vcr::use_cassette("zapi_perform_request-404", {
    url <- .zapi_build_request_url(
      scope = "user",
      identifier = Sys.getenv("ZOTERO_USER_ID"),
      endpoint = "invalid_endpoint"
    )

    expect_error(
      .zapi_perform_request(url = url),
      "Not found"
    )
  })
})


##
## .zapi_fetch_all()
##

test_that(".zapi_fetch_all() retrieves results from a single page", {
  vcr::use_cassette("zapi_fetch_all-single-page", {
    url <- .zapi_build_request_url(
      scope = "user",
      identifier = Sys.getenv("ZOTERO_USER_ID"),
      endpoint = "collections"
    )

    result <- .zapi_fetch_all(url = url)

    expect_type(result, "list")
    expect_gt(length(result), 0L)

    expect_true(
      all(
        vapply(
          result,
          function(x) is.list(x) && !is.null(x$key),
          logical(1)
        )
      )
    )
  })
})

test_that(".zapi_fetch_all() retrieves and combines multiple pages", {
  vcr::use_cassette("zapi_fetch_all-multiple-pages", {
    url <- .zapi_build_request_url(
      scope = "user",
      identifier = Sys.getenv("ZOTERO_USER_ID"),
      endpoint = "collections/5JMSHQJG/items",
      query_params = list(limit = 1)
    )

    result <- .zapi_fetch_all(url = url)

    expect_type(result, "list")

    # The collection must contain at least two items.
    expect_gte(length(result), 2L)

    expect_true(
      all(
        vapply(
          result,
          function(x) is.list(x) && !is.null(x$key),
          logical(1)
        )
      )
    )

    # Check that all retrieved items have unique keys.
    item_keys <- vapply(
      result,
      function(x) x$key,
      character(1)
    )

    expect_identical(
      anyDuplicated(item_keys),
      0L
    )
  })
})

test_that(".zapi_fetch_all() fails when a URL is requested twice", {
  state <- new.env(parent = emptyenv())
  state$requested_urls <- character()

  local_mocked_bindings(
    .zapi_perform_request = function(url, api_key, timeout) {
      state$requested_urls <- c(state$requested_urls, url)

      httr2::response(status_code = 200)
    },

    .zapi_parse_response = function(response) {
      list(list(key = "ABC"))
    },

    .zapi_get_pagination = function(response) {
      list(
        total_results = 10L,
        next_url = "https://api.zotero.org/users/123/items",
        has_next = TRUE
      )
    },

    .package = "zotapi"
  )

  url <- "https://api.zotero.org/users/123/items"

  expect_error(
    .zapi_fetch_all(url = url),
    "Pagination error: a previously requested URL was encountered"
  )

  # Ensure the repeated URL was never requested.
  expect_length(state$requested_urls, 1L)

  expect_identical(
    state$requested_urls,
    url
  )
})
