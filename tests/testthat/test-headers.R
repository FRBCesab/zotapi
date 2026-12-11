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
  withr::local_envvar(
    ZOTERO_API_KEY = ""
  )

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

test_that(".zapi_build_http_headers() includes API key (arg)", {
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

test_that(".zapi_build_http_headers() includes API key (env. var.)", {
  withr::local_envvar(
    ZOTERO_API_KEY = "environment_api_key"
  )

  headers <- .zapi_build_http_headers()

  expect_identical(
    headers[["Zotero-API-Key"]],
    "environment_api_key"
  )
})

test_that(".zapi_build_http_headers() uses explicit API key", {
  withr::local_envvar(
    ZOTERO_API_KEY = "environment_api_key"
  )

  headers <- .zapi_build_http_headers(
    api_key = "explicit_api_key"
  )

  expect_identical(
    headers[["Zotero-API-Key"]],
    "explicit_api_key"
  )
})

test_that(".zapi_build_http_headers() excludes API key when omitted", {
  withr::local_envvar(
    ZOTERO_API_KEY = ""
  )

  headers <- .zapi_build_http_headers()

  expect_false(
    "Zotero-API-Key" %in% names(headers)
  )

  expect_length(headers, 3L)

  withr::local_envvar(
    ZOTERO_API_KEY = NA
  )

  headers <- .zapi_build_http_headers()

  expect_named(
    headers,
    c(
      "Accept",
      "Zotero-API-Version",
      "User-Agent"
    )
  )

  expect_identical(
    headers[["Accept"]],
    .ZOTERO_HEADER_HTTP_ACCEPT
  )

  expect_identical(
    headers[["Zotero-API-Version"]],
    .ZOTERO_API_VERSION
  )
})

test_that(".zapi_build_http_headers() excludes invalid API key", {
  withr::local_envvar(
    ZOTERO_API_KEY = NA
  )

  headers <- .zapi_build_http_headers(
    api_key = ""
  )

  expect_false(
    "Zotero-API-Key" %in% names(headers)
  )
})
