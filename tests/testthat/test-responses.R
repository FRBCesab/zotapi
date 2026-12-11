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
