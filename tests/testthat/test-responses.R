##
## .zapi_check_response()
##

test_that(".zapi_check_response() accepts 2xx responses", {
  response <- httr2::response(status_code = 200)

  result <- withVisible(
    .zapi_check_response(response)
  )

  expect_false(result$visible)
  expect_identical(result$value, response)

  statuses <- c(200L, 201L, 202L, 204L)

  for (status in statuses) {
    response <- httr2::response(status_code = status)

    expect_no_error(
      .zapi_check_response(response)
    )
  }
})

test_that(".zapi_check_response() fails - 400 response", {
  response <- httr2::response(status_code = 400)

  expect_error(
    .zapi_check_response(response),
    "Bad request"
  )
})

test_that(".zapi_check_response() fails - 401 response", {
  response <- httr2::response(status_code = 401)

  expect_error(
    .zapi_check_response(response),
    "Unauthorized"
  )
})

test_that(".zapi_check_response() fails - 403 response", {
  response <- httr2::response(status_code = 403)

  expect_error(
    .zapi_check_response(response),
    "Forbidden"
  )
})

test_that(".zapi_check_response() fails - 404 response", {
  response <- httr2::response(status_code = 404)

  expect_error(
    .zapi_check_response(response),
    "Not found"
  )
})

test_that(".zapi_check_response() fails - 405 response", {
  response <- httr2::response(status_code = 405)

  expect_error(
    .zapi_check_response(response),
    "Method not allowed"
  )
})

test_that(".zapi_check_response() fails - 429 response", {
  response <- httr2::response(status_code = 429)

  expect_error(
    .zapi_check_response(response),
    "rate limit"
  )
})

test_that(".zapi_check_response() fails - 500 response", {
  response <- httr2::response(status_code = 500)

  expect_error(
    .zapi_check_response(response),
    "Internal server error"
  )
})

test_that(".zapi_check_response() fails - 503 response", {
  response <- httr2::response(status_code = 503)

  expect_error(
    .zapi_check_response(response),
    "temporarily unavailable"
  )
})

test_that(".zapi_check_response() fails - 418 response", {
  response <- httr2::response(status_code = 418)

  expect_error(
    .zapi_check_response(response),
    "HTTP request failed with status code 418"
  )
})


##
## .zapi_parse_response()
##

test_that(".zapi_parse_response() fails w/ invalid response", {
  expect_error(
    .zapi_parse_response(NULL),
    "Argument 'response' must be an httr2 response object"
  )

  expect_error(
    .zapi_parse_response("response"),
    "Argument 'response' must be an httr2 response object"
  )

  expect_error(
    .zapi_parse_response(list()),
    "Argument 'response' must be an httr2 response object"
  )
})

test_that(".zapi_parse_response() fails w/ invalid simplify", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('{"key": "value"}')
  )

  invalid_values <- list(
    "TRUE",
    1,
    0,
    NA,
    NA_character_,
    NULL,
    logical(0),
    c(TRUE, FALSE)
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_parse_response(response, simplify = value),
      "Argument 'simplify' must be TRUE or FALSE"
    )
  }
})

test_that(".zapi_parse_response() returns NULL w/ empty response", {
  response <- httr2::response(
    status_code = 200
  )

  expect_null(
    .zapi_parse_response(response)
  )
})

test_that(".zapi_parse_response() returns NULL w/ whitespace response", {
  responses <- c(
    " ",
    "   ",
    "\n",
    "\t",
    " \n\t "
  )

  for (body in responses) {
    response <- httr2::response(
      status_code = 200,
      body = charToRaw(body)
    )

    expect_null(
      .zapi_parse_response(response)
    )
  }
})

test_that(".zapi_parse_response() parses JSON objects", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('{"key": "value", "number": 42}')
  )

  result <- .zapi_parse_response(response)

  expect_type(result, "list")
  expect_identical(result$key, "value")
  expect_identical(result$number, 42L)
})

test_that(".zapi_parse_response() parses JSON arrays", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('[{"id": 1}, {"id": 2}]')
  )

  result <- .zapi_parse_response(response)

  expect_type(result, "list")
  expect_length(result, 2L)
  expect_identical(result[[1]]$id, 1L)
  expect_identical(result[[2]]$id, 2L)
})

test_that(".zapi_parse_response() preserves JSON structure by default", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('[{"id": 1}, {"id": 2}]')
  )

  result <- .zapi_parse_response(response)

  expect_type(result, "list")
  expect_type(result[[1]], "list")
  expect_type(result[[2]], "list")
})

test_that(".zapi_parse_response() simplifies JSON when requested", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('[{"id": 1}, {"id": 2}]')
  )

  result <- .zapi_parse_response(
    response,
    simplify = TRUE
  )

  expect_s3_class(result, "data.frame")
  expect_identical(result$id, c(1L, 2L))
})

test_that(".zapi_parse_response() parses JSON strings", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('"Hello Zotero"')
  )

  expect_identical(
    .zapi_parse_response(response),
    "Hello Zotero"
  )
})

test_that(".zapi_parse_response() parses JSON numbers", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw("42")
  )

  expect_identical(
    .zapi_parse_response(response),
    42L
  )
})

test_that(".zapi_parse_response() parses JSON booleans", {
  response_true <- httr2::response(
    status_code = 200,
    body = charToRaw("true")
  )

  response_false <- httr2::response(
    status_code = 200,
    body = charToRaw("false")
  )

  expect_identical(
    .zapi_parse_response(response_true),
    TRUE
  )

  expect_identical(
    .zapi_parse_response(response_false),
    FALSE
  )
})

test_that(".zapi_parse_response() handles JSON null", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw("null")
  )

  expect_null(
    .zapi_parse_response(response)
  )
})

test_that(".zapi_parse_response() fails w/ invalid JSON", {
  invalid_json <- c(
    "{",
    '{"key": }',
    '{"key": "value"',
    "[1, 2,]",
    "not JSON"
  )

  for (body in invalid_json) {
    response <- httr2::response(
      status_code = 200,
      body = charToRaw(body)
    )

    expect_error(
      .zapi_parse_response(response),
      "Failed to parse Zotero API JSON response"
    )
  }
})

test_that(".zapi_parse_response() propagates unexpected body errors", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw('{"key": "value"}')
  )

  local_mocked_bindings(
    resp_body_string = function(resp) {
      stop("Unexpected body retrieval error")
    },
    .package = "httr2"
  )

  expect_error(
    .zapi_parse_response(response),
    "Unexpected body retrieval error"
  )
})
