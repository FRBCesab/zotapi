##
## .zapi_filter_items()
##

test_that(".zapi_filter_items() removes notes and attachments", {
  items <- list(
    article = list(
      data = list(itemType = "journalArticle")
    ),
    note = list(
      data = list(itemType = "note")
    ),
    attachment = list(
      data = list(itemType = "attachment")
    ),
    book = list(
      data = list(itemType = "book")
    )
  )

  result <- .zapi_filter_items(items)

  expect_type(result, "list")
  expect_length(result, 2L)
  expect_named(result, c("article", "book"))

  expect_identical(
    vapply(
      result,
      function(x) x$data$itemType,
      character(1)
    ),
    c(
      article = "journalArticle",
      book = "book"
    )
  )
})

test_that(".zapi_filter_items() handles empty lists", {
  result <- .zapi_filter_items(list())

  expect_type(result, "list")
  expect_length(result, 0L)
})

test_that(".zapi_filter_items() preserves items when no filtering is needed", {
  items <- list(
    article = list(data = list(itemType = "journalArticle")),
    book = list(data = list(itemType = "book"))
  )

  expect_identical(
    .zapi_filter_items(items),
    items
  )
})

test_that(".zapi_filter_items() returns an empty list", {
  items <- list(
    note = list(data = list(itemType = "note")),
    attachment = list(data = list(itemType = "attachment"))
  )

  result <- .zapi_filter_items(items)

  expect_type(result, "list")
  expect_length(result, 0L)
})
