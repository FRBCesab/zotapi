##
## .zapi_get_api_key()
##

test_that(".zapi_get_api_key() returns an explicit API key", {
  expect_identical(
    .zapi_get_api_key("test_api_key"),
    "test_api_key"
  )
})

test_that(".zapi_get_api_key() returns the environment variable", {
  withr::local_envvar(
    ZOTERO_API_KEY = "environment_api_key"
  )

  expect_identical(
    .zapi_get_api_key(),
    "environment_api_key"
  )
})

test_that(".zapi_get_api_key() uses explicit API key if provided", {
  withr::local_envvar(
    ZOTERO_API_KEY = "environment_api_key"
  )

  expect_identical(
    .zapi_get_api_key("explicit_api_key"),
    "explicit_api_key"
  )
})

test_that(".zapi_get_api_key() fails w/ missing API key", {
  withr::local_envvar(
    ZOTERO_API_KEY = NA
  )

  expect_error(
    .zapi_get_api_key(),
    "A valid Zotero API key must be provided"
  )
})

test_that(".zapi_get_api_key() fails w/ empty API key", {
  expect_error(
    .zapi_get_api_key(""),
    "A valid Zotero API key must be provided"
  )

  expect_error(
    .zapi_get_api_key("   "),
    "A valid Zotero API key must be provided"
  )
})

test_that(".zapi_get_api_key() fails w/ invalid API key types", {
  invalid_keys <- list(
    123,
    TRUE,
    character(),
    c("key1", "key2")
  )

  for (api_key in invalid_keys) {
    expect_error(
      .zapi_get_api_key(api_key),
      "A valid Zotero API key must be provided"
    )
  }
})


test_that(".zapi_get_api_key() returns API key without modification", {
  api_key <- "  test_api_key  "

  expect_identical(
    .zapi_get_api_key(api_key),
    api_key
  )
})
