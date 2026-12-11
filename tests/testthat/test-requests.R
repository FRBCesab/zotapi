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
