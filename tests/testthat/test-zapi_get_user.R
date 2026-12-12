##
## zapi_get_user()
##

test_that("zapi_get_user() retrieves user information", {
  vcr::use_cassette("zapi_get_user-success", {
    result <- zapi_get_user()

    expect_s3_class(result, "data.frame")

    expect_named(
      result,
      c("user_id", "username")
    )

    expect_identical(
      nrow(result),
      1L
    )

    expect_type(result$user_id, "character")
    expect_type(result$username, "character")

    expect_true(nzchar(result$user_id))
    expect_true(nzchar(result$username))
  })
})

test_that("zapi_get_user() accepts an explicit API key", {
  vcr::use_cassette("zapi_get_user-success", {
    api_key <- Sys.getenv("ZOTERO_API_KEY")

    skip_if_not(nzchar(api_key))

    result <- zapi_get_user(api_key = api_key)

    expect_s3_class(result, "data.frame")
    expect_named(result, c("user_id", "username"))
  })
})

test_that("zapi_get_user() fails when API key is unavailable", {
  withr::local_envvar(
    ZOTERO_API_KEY = NA_character_
  )

  expect_error(
    zapi_get_user(),
    "A valid Zotero API key is required."
  )
})

test_that("zapi_get_user() fails with invalid API response structure", {
  invalid_responses <- list(
    NULL,
    list(),
    list(
      userID = "9999999",
      username = "jdoe"
    ),
    list(
      userID = 9999999,
      username = NA_character_
    ),
    list(
      userID = 9999999,
      username = ""
    ),
    list(
      userID = 9999999,
      username = "   "
    )
  )

  for (user in invalid_responses) {
    response <- httr2::response(
      status_code = 200,
      body = charToRaw(jsonlite::toJSON(
        user,
        auto_unbox = TRUE,
        null = "null"
      ))
    )

    testthat::local_mocked_bindings(
      .zapi_perform_request = function(...) response,
      .zapi_parse_response = function(...) user
    )

    expect_error(
      zapi_get_user(api_key = "test-api-key"),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that("zapi_get_user() returns user ID as character", {
  user <- list(
    userID = 9999999,
    username = "jdoe"
  )

  testthat::local_mocked_bindings(
    .zapi_perform_request = function(...) {
      httr2::response(status_code = 200)
    },
    .zapi_parse_response = function(...) user
  )

  result <- zapi_get_user(api_key = "test-api-key")

  expect_identical(
    result$user_id,
    "9999999"
  )

  expect_identical(
    result$username,
    "jdoe"
  )
})
