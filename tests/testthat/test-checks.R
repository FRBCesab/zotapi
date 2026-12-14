##
## .zapi_check_library_id()
##

test_that(".zapi_check_library_id() accepts valid numeric IDs", {
  expect_invisible(
    .zapi_check_library_id(9999999)
  )

  expect_invisible(
    .zapi_check_library_id(9)
  )
})

test_that(".zapi_check_library_id() accepts valid character IDs", {
  expect_invisible(
    .zapi_check_library_id("9999999")
  )

  expect_invisible(
    .zapi_check_library_id("1")
  )

  # Leading zeros are accepted
  expect_invisible(
    .zapi_check_library_id("00123")
  )
})

test_that(".zapi_check_library_id() rejects invalid types", {
  invalid_values <- list(
    TRUE,
    FALSE,
    list(123),
    data.frame(id = 123),
    factor("123")
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_library_id(value),
      "must be a numeric or character identifier"
    )
  }
})

test_that(".zapi_check_library_id() rejects invalid values", {
  invalid_values <- list(
    NA_real_,
    NA_character_,
    NaN,
    Inf,
    -Inf,
    0,
    -1,
    1.5,
    -1.5,
    "abc",
    "-123",
    "0",
    "",
    " ",
    "123abc",
    "1.5",
    "1e3",
    c(123, 456),
    character(),
    numeric()
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_library_id(value),
      "must be a positive numeric identifier"
    )
  }
})

test_that(".zapi_check_library_id() accepts large character IDs", {
  expect_invisible(
    .zapi_check_library_id("999999999999999999999")
  )
})


##
## .zapi_check_logical()
##

test_that(".zapi_check_logical() accepts TRUE", {
  expect_invisible(
    .zapi_check_logical(TRUE, "detailed")
  )
})

test_that(".zapi_check_logical() accepts FALSE", {
  expect_invisible(
    .zapi_check_logical(FALSE, "detailed")
  )
})

test_that(".zapi_check_logical() rejects invalid types", {
  invalid_values <- list(
    1,
    0,
    1L,
    0L,
    "TRUE",
    "FALSE",
    "true",
    "false",
    "yes",
    NULL,
    list(TRUE),
    factor("TRUE")
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_logical(value, "detailed"),
      "Argument 'detailed' must be TRUE or FALSE"
    )
  }
})

test_that(".zapi_check_logical() rejects missing values", {
  expect_error(
    .zapi_check_logical(NA, "detailed"),
    "Argument 'detailed' must be TRUE or FALSE"
  )

  expect_error(
    .zapi_check_logical(NA_integer_, "detailed"),
    "Argument 'detailed' must be TRUE or FALSE"
  )
})

test_that(".zapi_check_logical() rejects vectors", {
  invalid_values <- list(
    c(TRUE, FALSE),
    c(TRUE, TRUE),
    logical(0)
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_logical(value, "detailed"),
      "Argument 'detailed' must be TRUE or FALSE"
    )
  }
})

test_that(".zapi_check_logical() uses the supplied argument name", {
  expect_error(
    .zapi_check_logical(1, "simplify"),
    "Argument 'simplify' must be TRUE or FALSE"
  )

  expect_error(
    .zapi_check_logical(NA, "detailed"),
    "Argument 'detailed' must be TRUE or FALSE"
  )
})


##
## .zapi_check_scope()
##

test_that(".zapi_check_scope() accepts valid scopes", {
  expect_invisible(
    .zapi_check_scope("user")
  )

  expect_invisible(
    .zapi_check_scope("group")
  )
})

test_that(".zapi_check_scope() rejects invalid types", {
  invalid_values <- list(
    TRUE,
    FALSE,
    1,
    0,
    list("user"),
    data.frame(scope = "user"),
    factor("user")
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_scope(value),
      "must be either 'user' or 'group'"
    )
  }
})

test_that(".zapi_check_scope() rejects missing values", {
  expect_error(
    .zapi_check_scope(NA_character_),
    "must be either 'user' or 'group'"
  )
})

test_that(".zapi_check_scope() rejects invalid lengths", {
  invalid_values <- list(
    character(),
    c("user", "group"),
    c("user", "user"),
    c("group", "group")
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_scope(value),
      "must be either 'user' or 'group'"
    )
  }
})

test_that(".zapi_check_scope() rejects invalid values", {
  invalid_values <- c(
    "",
    "User",
    "Group",
    "USER",
    "GROUP",
    "library",
    "users",
    "groups",
    " user",
    "group ",
    "user ",
    " group"
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_check_scope(value),
      "must be either 'user' or 'group'"
    )
  }
})


##
## .zapi_check_key()
##

test_that(".zapi_check_key() accepts valid Zotero keys", {
  expect_invisible(.zapi_check_key("YLM2YQ7F"))
  expect_invisible(.zapi_check_key("12345678"))
  expect_invisible(.zapi_check_key("ABCDEFGH"))
})

test_that(".zapi_check_key() rejects invalid keys", {
  invalid_keys <- list(
    NULL,
    NA_character_,
    "",
    "ABC",
    "ABCDEFGHI",
    "ABCDEFG!",
    "ABC DEF12",
    c("YLM2YQ7F", "ABCDEFGH"),
    12345678,
    TRUE
  )

  for (key in invalid_keys) {
    expect_error(
      .zapi_check_key(key),
      "'key' must be an eight-character alphanumeric string."
    )
  }
})
