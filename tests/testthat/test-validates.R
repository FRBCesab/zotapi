##
## .zapi_validate_groups()
##

# Helper to create a valid basic group
make_basic_group <- function() {
  list(
    id = 123,
    data = list(
      name = "GRPNAME"
    )
  )
}

# Helper to create a valid detailed group
make_detailed_group <- function() {
  list(
    id = 123,
    links = list(
      self = list(
        href = "https://api.zotero.org/groups/123"
      ),
      alternate = list(
        href = "https://www.zotero.org/groups/GRPNAME"
      )
    ),
    meta = list(
      lastModified = "2026-09-21T13:47:12Z",
      numItems = 754
    ),
    data = list(
      id = 123,
      name = "GRPNAME",
      type = "PublicClosed",
      libraryEditing = "admins",
      libraryReading = "all"
    )
  )
}

test_that(".zapi_validate_groups() accepts valid basic groups", {
  groups <- list(
    make_basic_group()
  )

  expect_invisible(
    .zapi_validate_groups(groups)
  )
})

test_that(".zapi_validate_groups() accepts multiple basic groups", {
  groups <- list(
    make_basic_group(),
    make_basic_group()
  )

  groups[[2]]$id <- 1234567
  groups[[2]]$data$name <- "Another group"

  expect_invisible(
    .zapi_validate_groups(groups)
  )
})

test_that(".zapi_validate_groups() accepts valid detailed groups", {
  groups <- list(
    make_detailed_group()
  )

  expect_invisible(
    .zapi_validate_groups(
      groups,
      detailed = TRUE
    )
  )
})

test_that(".zapi_validate_groups() accepts empty results", {
  expect_invisible(
    .zapi_validate_groups(list())
  )

  expect_invisible(
    .zapi_validate_groups(
      list(),
      detailed = TRUE
    )
  )
})


test_that(".zapi_validate_groups() does not require all fields if !detailed", {
  groups <- list(
    make_basic_group()
  )

  expect_invisible(
    .zapi_validate_groups(
      groups,
      detailed = FALSE
    )
  )
})

test_that(".zapi_validate_groups() fails with invalid basic groups", {
  invalid_groups <- list(
    list(),
    "invalid",
    123,
    list(
      id = "123",
      data = list(name = "GRPNAME")
    ),
    list(
      id = NA_real_,
      data = list(name = "GRPNAME")
    ),
    list(
      id = Inf,
      data = list(name = "GRPNAME")
    ),
    list(
      id = 123,
      data = list()
    ),
    list(
      id = 123,
      data = list(name = NA_character_)
    ),
    list(
      id = 123,
      data = list(name = 123)
    ),
    list(
      id = c(123, 4784006),
      data = list(name = "GRPNAME")
    ),
    list(
      id = 123,
      data = list(name = c("GRPNAME", "Another group"))
    )
  )

  for (group in invalid_groups) {
    expect_error(
      .zapi_validate_groups(list(group)),
      "Unexpected Zotero API response structure for groups"
    )
  }
})

test_that(".zapi_validate_groups() fails with invalid detailed groups", {
  valid_group <- make_detailed_group()

  # Missing links
  group <- valid_group
  group$links <- NULL

  # Missing self URL
  invalid_groups <- list(group)

  group <- valid_group
  group$links$self <- NULL
  invalid_groups[[2]] <- group

  # Invalid self URL
  group <- valid_group
  group$links$self$href <- 123
  invalid_groups[[3]] <- group

  # Missing alternate URL
  group <- valid_group
  group$links$alternate <- NULL
  invalid_groups[[4]] <- group

  # Invalid alternate URL
  group <- valid_group
  group$links$alternate$href <- NA_character_
  invalid_groups[[5]] <- group

  # Missing metadata
  group <- valid_group
  group$meta <- NULL
  invalid_groups[[6]] <- group

  # Invalid lastModified
  group <- valid_group
  group$meta$lastModified <- 123
  invalid_groups[[7]] <- group

  # Invalid numItems
  group <- valid_group
  group$meta$numItems <- NA_real_
  invalid_groups[[8]] <- group

  # Invalid group type
  group <- valid_group
  group$data$type <- 123
  invalid_groups[[9]] <- group

  # Invalid library editing
  group <- valid_group
  group$data$libraryEditing <- NA_character_
  invalid_groups[[10]] <- group

  # Invalid library reading
  group <- valid_group
  group$data$libraryReading <- 123
  invalid_groups[[11]] <- group

  for (group in invalid_groups) {
    expect_error(
      .zapi_validate_groups(
        list(group),
        detailed = TRUE
      ),
      "Unexpected Zotero API response structure for groups"
    )
  }
})

test_that(".zapi_validate_groups() fails if one group is invalid", {
  groups <- list(
    make_basic_group(),
    list(id = 123)
  )

  expect_error(
    .zapi_validate_groups(groups),
    "Unexpected Zotero API response structure for groups"
  )
})

test_that(".zapi_validate_groups() validates every detailed group", {
  groups <- list(
    make_detailed_group(),
    make_detailed_group()
  )

  groups[[2]]$meta$numItems <- NA_real_

  expect_error(
    .zapi_validate_groups(
      groups,
      detailed = TRUE
    ),
    "Unexpected Zotero API response structure for groups"
  )
})


##
## .zapi_validate_collections()
##

test_that(".zapi_validate_collections() accepts valid collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    )
  )

  expect_invisible(
    .zapi_validate_collections(collections)
  )
})

test_that(".zapi_validate_collections() accepts empty collections", {
  expect_invisible(
    .zapi_validate_collections(list())
  )
})

test_that(".zapi_validate_collections() rejects invalid input types", {
  invalid_inputs <- list(
    NULL,
    "collections",
    123,
    TRUE,
    data.frame(key = "AAAA1111")
  )

  for (input in invalid_inputs) {
    expect_error(
      .zapi_validate_collections(input),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid structures", {
  invalid_collections <- list(
    NULL,
    "collection",
    123,
    list(),
    list(key = "AAAA1111"),
    list(
      key = "AAAA1111",
      data = NULL
    )
  )

  for (collection in invalid_collections) {
    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid collection keys", {
  invalid_keys <- list(
    NULL,
    NA_character_,
    "",
    c("AAAA1111", "BBBB2222"),
    123,
    TRUE
  )

  for (key in invalid_keys) {
    collection <- list(
      key = key,
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid data keys", {
  invalid_keys <- list(
    NULL,
    NA_character_,
    "",
    c("AAAA1111", "BBBB2222"),
    123,
    TRUE
  )

  for (key in invalid_keys) {
    collection <- list(
      key = "AAAA1111",
      data = list(
        key = key,
        name = "Ecology",
        parentCollection = FALSE
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects mismatched collection keys", {
  collection <- list(
    key = "AAAA1111",
    data = list(
      key = "BBBB2222",
      name = "Ecology",
      parentCollection = FALSE
    )
  )

  expect_error(
    .zapi_validate_collections(list(collection)),
    "Unexpected Zotero API response structure"
  )
})

test_that(".zapi_validate_collections() rejects invalid collection names", {
  invalid_names <- list(
    NULL,
    NA_character_,
    123,
    TRUE,
    c("Ecology", "Climate change")
  )

  for (name in invalid_names) {
    collection <- list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = name,
        parentCollection = FALSE
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects invalid parent identifiers", {
  invalid_parents <- list(
    NULL,
    NA_character_,
    "",
    123,
    TRUE,
    c("AAAA1111", "BBBB2222"),
    NA,
    c(TRUE, FALSE)
  )

  for (parent in invalid_parents) {
    collection <- list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = parent
      )
    )

    expect_error(
      .zapi_validate_collections(list(collection)),
      "Unexpected Zotero API response structure"
    )
  }
})

test_that(".zapi_validate_collections() rejects duplicate collection keys", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Climate change",
        parentCollection = FALSE
      )
    )
  )

  expect_error(
    .zapi_validate_collections(collections),
    "Duplicate collection keys"
  )
})

test_that(".zapi_validate_collections() rejects missing parent collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Field studies",
        parentCollection = "BBBB2222"
      )
    )
  )

  expect_error(
    .zapi_validate_collections(collections),
    "parent collections are missing"
  )
})

test_that(".zapi_validate_collections() accepts multiple top-level coll.", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Climate change",
        parentCollection = FALSE
      )
    )
  )

  expect_invisible(
    .zapi_validate_collections(collections)
  )
})

test_that(".zapi_validate_collections() accepts children before parents", {
  collections <- list(
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    ),
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  expect_invisible(
    .zapi_validate_collections(collections)
  )
})


##
## .zapi_format_collections()
##

test_that(".zapi_format_collections() formats valid collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    )
  )

  expected <- data.frame(
    collection_name = c("Ecology", "Field studies"),
    collection_key = c("AAAA1111", "BBBB2222"),
    parent_collection_key = c(NA_character_, "AAAA1111"),
    stringsAsFactors = FALSE
  )

  result <- .zapi_format_collections(collections)

  expect_identical(result, expected)
})

test_that(".zapi_format_collections() handles top-level collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_identical(
    result$parent_collection_key,
    NA_character_
  )
})

test_that(".zapi_format_collections() handles nested collections", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    ),
    list(
      key = "CCCC3333",
      data = list(
        key = "CCCC3333",
        name = "Sampling",
        parentCollection = "BBBB2222"
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_identical(
    result$parent_collection_key,
    c(NA_character_, "AAAA1111", "BBBB2222")
  )
})

test_that(".zapi_format_collections() handles empty collections", {
  result <- .zapi_format_collections(list())

  expected <- data.frame(
    collection_name = character(),
    collection_key = character(),
    parent_collection_key = character(),
    stringsAsFactors = FALSE
  )

  expect_identical(result, expected)
})

test_that(".zapi_format_collections() returns the expected columns", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_named(
    result,
    c(
      "collection_name",
      "collection_key",
      "parent_collection_key"
    )
  )
})

test_that(".zapi_format_collections() returns character columns", {
  collections <- list(
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_true(
    all(vapply(result, is.character, logical(1)))
  )
})

test_that(".zapi_format_collections() preserves input order", {
  collections <- list(
    list(
      key = "CCCC3333",
      data = list(
        key = "CCCC3333",
        name = "Sampling",
        parentCollection = "BBBB2222"
      )
    ),
    list(
      key = "AAAA1111",
      data = list(
        key = "AAAA1111",
        name = "Ecology",
        parentCollection = FALSE
      )
    ),
    list(
      key = "BBBB2222",
      data = list(
        key = "BBBB2222",
        name = "Field studies",
        parentCollection = "AAAA1111"
      )
    )
  )

  result <- .zapi_format_collections(collections)

  expect_identical(
    result$collection_key,
    c("CCCC3333", "AAAA1111", "BBBB2222")
  )
})



##
## .zapi_validate_items()
##

# Helper to construct a minimal valid item
make_valid_item <- function() {
  list(
    key = "ABC123",
    data = list(
      key = "ABC123",
      itemType = "journalArticle",
      title = "Document title",
      date = "9999",
      creators = list(),
      tags = list(),
      collections = list()
    )
  )
}


test_that(".zapi_validate_items() accepts valid items", {
  expect_invisible(
    .zapi_validate_items(list(make_valid_item()))
  )

  expect_invisible(
    .zapi_validate_items(list(
      make_valid_item(),
      make_valid_item()
    ))
  )
})


test_that(".zapi_validate_items() accepts an empty list", {
  expect_invisible(
    .zapi_validate_items(list())
  )
})


test_that(".zapi_validate_items() rejects invalid input types", {
  invalid_values <- list(
    NULL,
    TRUE,
    123,
    "items",
    data.frame(key = "ABC123"),
    matrix(1:4, nrow = 2)
  )

  for (value in invalid_values) {
    expect_error(
      .zapi_validate_items(value),
      "Argument 'items' must be a list"
    )
  }
})


test_that(".zapi_validate_items() rejects invalid item structures", {
  invalid_items <- list(
    NULL,
    "invalid",
    123,
    data.frame(key = "ABC123"),
    list(),
    unname(make_valid_item())
  )

  for (item in invalid_items) {
    expect_error(
      .zapi_validate_items(list(item)),
      "Item 1"
    )
  }
})


##
## Item key
##

test_that(".zapi_validate_items() accepts valid item keys", {
  item <- make_valid_item()

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() rejects missing item keys", {
  item <- make_valid_item()
  item$key <- NULL

  expect_error(
    .zapi_validate_items(list(item)),
    "non-empty character 'key'"
  )
})


test_that(".zapi_validate_items() rejects invalid item keys", {
  invalid_values <- list(
    NA_character_,
    "",
    character(),
    c("ABC123", "DEF456"),
    123,
    TRUE
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$key <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "non-empty character 'key'"
    )
  }
})


##
## Item data
##

test_that(".zapi_validate_items() rejects missing or invalid data", {
  invalid_values <- list(
    NULL,
    "invalid",
    123,
    data.frame(key = "ABC123"),
    list()
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "named list 'data'"
    )
  }
})


##
## data$key
##

test_that(".zapi_validate_items() rejects missing data keys", {
  item <- make_valid_item()
  item$data$key <- NULL

  expect_error(
    .zapi_validate_items(list(item)),
    "valid character 'data\\$key'"
  )
})


test_that(".zapi_validate_items() rejects invalid data keys", {
  invalid_values <- list(
    NA_character_,
    character(),
    "",
    c("ABC123", "DEF456"),
    123,
    TRUE
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$key <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "valid character 'data\\$key'"
    )
  }
})


test_that(".zapi_validate_items() checks identifier consistency", {
  item <- make_valid_item()
  item$data$key <- "DEF456"

  expect_error(
    .zapi_validate_items(list(item)),
    "inconsistent 'key' and 'data\\$key'"
  )
})


##
## data$itemType
##

test_that(".zapi_validate_items() rejects missing item types", {
  item <- make_valid_item()
  item$data$itemType <- NULL

  expect_error(
    .zapi_validate_items(list(item)),
    "character 'data\\$itemType'"
  )
})


test_that(".zapi_validate_items() rejects invalid item types", {
  invalid_values <- list(
    NA_character_,
    character(),
    123,
    TRUE
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$itemType <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "character 'data\\$itemType'"
    )
  }
})


##
## data$title
##

test_that(".zapi_validate_items() accepts valid titles", {
  valid_titles <- c(
    "An example article",
    "A book title",
    ""
  )

  for (title in valid_titles) {
    item <- make_valid_item()
    item$data$title <- title

    expect_invisible(
      .zapi_validate_items(list(item))
    )
  }
})


test_that(".zapi_validate_items() rejects missing titles", {
  item <- make_valid_item()
  item$data$title <- NULL

  expect_error(
    .zapi_validate_items(list(item)),
    "character 'data\\$title'"
  )
})


test_that(".zapi_validate_items() rejects invalid titles", {
  invalid_values <- list(
    NA_character_,
    123,
    TRUE,
    character(),
    c("Title 1", "Title 2")
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$title <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "character 'data\\$title'"
    )
  }
})


##
## data$date
##

test_that(".zapi_validate_items() accepts valid dates", {
  valid_dates <- c(
    "2016",
    "2016-05",
    "2016-05-23",
    "Spring 2016",
    "c. 2010",
    ""
  )

  for (date in valid_dates) {
    item <- make_valid_item()
    item$data$date <- date

    expect_invisible(
      .zapi_validate_items(list(item))
    )
  }
})


test_that(".zapi_validate_items() rejects missing dates", {
  item <- make_valid_item()
  item$data$date <- NULL

  expect_error(
    .zapi_validate_items(list(item)),
    "character 'data\\$date'"
  )
})


test_that(".zapi_validate_items() rejects invalid dates", {
  invalid_values <- list(
    NA_character_,
    2016,
    TRUE,
    character(),
    c("2016", "2017")
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$date <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "character 'data\\$date'"
    )
  }
})


##
## data$creators
##

test_that(".zapi_validate_items() accepts valid creators", {
  item <- make_valid_item()

  item$data$creators <- list(
    list(
      creatorType = "author",
      firstName = "John",
      lastName = "Smith"
    )
  )

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() accepts empty creators", {
  item <- make_valid_item()
  item$data$creators <- list()

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() rejects missing creators", {
  item <- make_valid_item()
  item$data$creators <- NULL

  expect_error(
    .zapi_validate_items(list(item)),
    "list 'data\\$creators'"
  )
})


test_that(".zapi_validate_items() rejects absent creators", {
  item <- make_valid_item()
  item$data <- item$data[
    names(item$data) != "creators"
  ]

  expect_error(
    .zapi_validate_items(list(item)),
    "list 'data\\$creators'"
  )
})


test_that(".zapi_validate_items() rejects invalid creators", {
  invalid_values <- list(
    "author",
    123,
    TRUE
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$creators <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "list 'data\\$creators'"
    )
  }
})


##
## data$tags
##

test_that(".zapi_validate_items() accepts optional missing tags", {
  item <- make_valid_item()
  item$data$tags <- NULL

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() accepts absent tags", {
  item <- make_valid_item()
  item$data$tags <- NULL

  item$data <- item$data[
    names(item$data) != "tags"
  ]

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() rejects invalid tags", {
  invalid_values <- list(
    "tag",
    123,
    TRUE
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$tags <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "field 'data\\$tags' must be a list"
    )
  }
})


##
## data$collections
##

test_that(".zapi_validate_items() accepts valid collections", {
  item <- make_valid_item()

  item$data$collections <- list(
    "48VPHJWQ",
    "5JMSHQJG",
    "ZJEIJ9UL"
  )

  expect_invisible(
    .zapi_validate_items(list(item))
  )

  item$data$collections <- character()

  expect_invisible(
    .zapi_validate_items(list(item))
  )

  item$data$collections <- c(
    "48VPHJWQ",
    "5JMSHQJG"
  )

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() accepts optional missing collections", {
  item <- make_valid_item()
  item$data$collections <- NULL

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() accepts absent collections", {
  item <- make_valid_item()
  item$data <- item$data[
    names(item$data) != "collections"
  ]

  expect_invisible(
    .zapi_validate_items(list(item))
  )
})


test_that(".zapi_validate_items() rejects invalid collections", {
  invalid_values <- list(
    123,
    TRUE,
    list(NA_character_),
    list(""),
    list(123)
  )

  for (value in invalid_values) {
    item <- make_valid_item()
    item$data$collections <- value

    expect_error(
      .zapi_validate_items(list(item)),
      "field 'data\\$collections'"
    )
  }
})
