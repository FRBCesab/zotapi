##
## .zapi_build_user_agent()
##

test_that(".zapi_build_user_agent() returned a character string", {
  user_agent <- .zapi_build_user_agent()

  expect_type(user_agent, "character")
  expect_length(user_agent, 1L)
  expect_false(is.na(user_agent))
})

test_that(".zapi_build_user_agent() returns the package name", {
  user_agent <- .zapi_build_user_agent()

  expect_match(user_agent, "^zotapi/")
})

test_that(".zapi_build_user_agent() contains the installed package version", {
  user_agent <- .zapi_build_user_agent()

  package_version <- utils::packageVersion("zotapi")

  expect_match(
    user_agent,
    paste0(
      "^zotapi/",
      package_version
    )
  )
})

test_that(".zapi_build_user_agent() contains the current R version", {
  user_agent <- .zapi_build_user_agent()

  r_version <- getRversion()

  expect_match(
    user_agent,
    paste0(
      "\\(R ",
      r_version,
      "\\)$"
    )
  )
})

test_that(".zapi_build_user_agent() follows the expected format", {
  user_agent <- .zapi_build_user_agent()

  expect_match(
    user_agent,
    paste0(
      "^zotapi/",
      "[0-9]+\\.[0-9]+\\.[0-9]+(\\.[0-9]+)? ",
      "\\(R [0-9]+\\.[0-9]+\\.[0-9]+\\)$"
    )
  )
})


##
## .zapi_build_http_headers()
##

test_that(".zapi_build_http_headers() returned a named character vector", {
  headers <- .zapi_build_http_headers()

  expect_type(headers, "character")
  expect_named(headers)
  expect_true(length(headers) > 0L)
})

test_that(".zapi_build_http_headers() returns the required standard headers", {
  headers <- .zapi_build_http_headers()

  expect_named(
    headers,
    c(
      "Accept",
      "Zotero-API-Version",
      "User-Agent"
    )
  )
})

test_that(".zapi_build_http_headers() returns expected values", {
  headers <- .zapi_build_http_headers()

  expect_equal(
    headers[["Accept"]],
    .ZOTERO_HEADER_HTTP_ACCEPT
  )

  expect_equal(
    headers[["Zotero-API-Version"]],
    .ZOTERO_API_VERSION
  )

  expect_equal(
    headers[["User-Agent"]],
    .zapi_build_user_agent()
  )
})


test_that(".zapi_build_http_headers() includes API key when provided", {
  api_key <- "test-api-key"

  headers <- .zapi_build_http_headers(
    api_key = api_key
  )

  expect_equal(
    headers[["Zotero-API-Key"]],
    api_key
  )

  expect_length(headers, 4L)
})


test_that(".zapi_build_http_headers() excludes API key when omitted", {
  headers <- .zapi_build_http_headers()

  expect_false(
    "Zotero-API-Key" %in% names(headers)
  )

  expect_length(headers, 3L)
})


test_that(".zapi_build_http_headers() fails with invalid API keys", {
  invalid_keys <- list(
    "",
    NA_character_,
    c("key1", "key2"),
    123,
    TRUE
  )

  for (api_key in invalid_keys) {
    expect_error(
      .zapi_build_http_headers(api_key),
      "Argument 'api_key' must be NULL or a non-empty character string."
    )
  }
})
