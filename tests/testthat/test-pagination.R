##
## .zapi_get_pagination()
##

test_that(".zapi_get_pagination() fails w/ invalid response", {
  expect_error(
    .zapi_get_pagination(NULL),
    "Argument 'response' must be an httr2 response object."
  )

  expect_error(
    .zapi_get_pagination("response"),
    "Argument 'response' must be an httr2 response object."
  )

  expect_error(
    .zapi_get_pagination(list()),
    "Argument 'response' must be an httr2 response object."
  )
})

test_that(".zapi_get_pagination() handles missing headers", {
  response <- httr2::response(
    status_code = 200
  )

  result <- .zapi_get_pagination(response)

  expect_named(
    result,
    c("total_results", "next_url", "has_next")
  )

  expect_null(result$total_results)
  expect_null(result$next_url)
  expect_identical(result$has_next, FALSE)
})

test_that(".zapi_get_pagination() extracts Total-Results", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "42"
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$total_results, 42L)
  expect_null(result$next_url)
  expect_identical(result$has_next, FALSE)
})

test_that(".zapi_get_pagination() trims Total-Results", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "  42  "
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$total_results, 42L)
})

test_that(".zapi_get_pagination() accepts zero Total-Results", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "0"
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$total_results, 0L)
})

test_that(".zapi_get_pagination() fails w/ invalid Total-Results", {
  invalid_values <- c(
    "",
    "abc",
    "-1",
    "1.5",
    "1,000",
    "42abc",
    "2147483648",
    "999999999999999999999"
  )

  for (value in invalid_values) {
    response <- httr2::response(
      status_code = 200,
      headers = list(
        "Total-Results" = value
      )
    )

    expect_error(
      .zapi_get_pagination(response),
      "Invalid 'Total-Results' response header"
    )
  }
})

test_that(".zapi_get_pagination() extracts next URL", {
  next_url <- "https://api.zotero.org/users/123/items?start=100"

  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Link" = paste0(
        "<",
        next_url,
        ">; rel=\"next\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$next_url, next_url)
  expect_identical(result$has_next, TRUE)
})

test_that(".zapi_get_pagination() extracts unquoted next relation", {
  next_url <- "https://api.zotero.org/users/123/items?start=100"

  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Link" = paste0(
        "<",
        next_url,
        ">; rel=next"
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$next_url, next_url)
  expect_identical(result$has_next, TRUE)
})

test_that(".zapi_get_pagination() ignores previous page link", {
  previous_url <- "https://api.zotero.org/users/123/items?start=0"

  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Link" = paste0(
        "<",
        previous_url,
        ">; rel=\"prev\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_null(result$next_url)
  expect_identical(result$has_next, FALSE)
})

test_that(".zapi_get_pagination() ignores first, last and alternate links", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Link" = paste0(
        "<https://api.zotero.org/users/123/items>; rel=\"first\", ",
        "<https://api.zotero.org/users/123/items?start=200>; rel=\"last\", ",
        "<https://www.zotero.org/users/123/items>; rel=\"alternate\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_null(result$next_url)
  expect_identical(result$has_next, FALSE)
})

test_that(".zapi_get_pagination() extracts next URL among multiple links", {
  previous_url <- "https://api.zotero.org/users/123/items?start=0"
  next_url <- "https://api.zotero.org/users/123/items?start=100"
  last_url <- "https://api.zotero.org/users/123/items?start=200"

  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Link" = paste0(
        "<",
        previous_url,
        ">; rel=\"prev\", ",
        "<",
        next_url,
        ">; rel=\"next\", ",
        "<",
        last_url,
        ">; rel=\"last\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$next_url, next_url)
  expect_identical(result$has_next, TRUE)
})

test_that(".zapi_get_pagination() handles empty Link header", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Link" = ""
    )
  )

  result <- .zapi_get_pagination(response)

  expect_null(result$next_url)
  expect_identical(result$has_next, FALSE)
})

test_that(".zapi_get_pagination() handles a single-result Zotero response", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "1",
      "Link" = paste0(
        "<https://api.zotero.org/users/123/collections>; rel=\"first\", ",
        "<https://api.zotero.org/users/123/collections>; rel=\"prev\", ",
        "<https://api.zotero.org/users/123/collections>; rel=\"last\", ",
        "<https://www.zotero.org/users/123/collections>; rel=\"alternate\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(
    result,
    list(
      total_results = 1L,
      next_url = NULL,
      has_next = FALSE
    )
  )
})

test_that(".zapi_get_pagination() handles a multi-page Zotero response", {
  next_url <- paste0(
    "https://api.zotero.org/users/123/",
    "collections/ZJEIJ9UL/items?limit=1&start=5"
  )

  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "53",
      "Link" = paste0(
        "<https://api.zotero.org/users/123?limit=1>; rel=\"first\", ",
        "<https://api.zotero.org/users/123?limit=1&start=3>; rel=\"prev\", ",
        "<",
        next_url,
        ">; rel=\"next\", ",
        "<https://api.zotero.org/users/123?limit=1&start=52>; rel=\"last\", ",
        "<https://www.zotero.org/users/123>; rel=\"alternate\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(
    result,
    list(
      total_results = 53L,
      next_url = next_url,
      has_next = TRUE
    )
  )
})

test_that(".zapi_get_pagination() does not infer next page", {
  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "53"
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(result$total_results, 53L)
  expect_null(result$next_url)
  expect_identical(result$has_next, FALSE)
})

test_that(".zapi_get_pagination() extracts all pagination information", {
  next_url <- "https://api.zotero.org/users/123/items?start=100"

  response <- httr2::response(
    status_code = 200,
    headers = list(
      "Total-Results" = "250",
      "Link" = paste0(
        "<",
        next_url,
        ">; rel=\"next\""
      )
    )
  )

  result <- .zapi_get_pagination(response)

  expect_identical(
    result,
    list(
      total_results = 250L,
      next_url = next_url,
      has_next = TRUE
    )
  )
})
